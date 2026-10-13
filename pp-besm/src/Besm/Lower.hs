{-# LANGUAGE DataKinds #-}

module Besm.Lower (
  module Besm.Lower,
  S.Address (..),
  S.unVar,
) where

import qualified Besm.Syntax as S

import qualified Besm.Syntax.NonStandard as NS
import Data.BitVector.Sized
import Data.Either (partitionEithers)
import Data.Function (on)
import Data.List
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NL
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word

{-
  """
  All information on the problem is always divided into the following four groups:

  1. Information on variable addresses.
  2. Information on parameters.
  3. A list of constants and variable quantities, termed below
     formally information on constants
  4. Information on the logical scheme or, as it will be also
     termed, information on the programme.
  """

  There are additional blocks of information that are introduced:

  - Alpha, Beta, Gamma: Related to coding loops
  - Zero (0): Reserved for 'standard-routines'

  This module converts a programme from the source level AST to a linear IR token stream
  which makes it simpler to encode into the binary input format that the BESM uses.

-}

data Programme = PP
  { variableAddresses :: BlockV
  , parameters :: [ParameterInfo]
  , constants :: [Constant]
  , programme :: [Operator]
  , block0Len :: Word16
  , blockAlphaLen :: Word16
  , blockGammaLen :: Word16
  , blockBetaLen :: Word16
  -- , blockBetLen -- Beta block takes remaining space to addr 02FF
  }
  deriving (Show)

data ArithOperator -- Arithmetic, Logical, Non-Standard
  = LParen
  | NLParen Word8 -- N left parentheses, saves space for N > 2
  | Plus
  | Minus
  | RParen
  | NRParen Word8
  | AssignNoNormalize
  | Print
  | Assign
  | Times
  | Colon -- Division
  | Square
  | Cube
  | Cotan
  | Tan
  | Ln
  | SquareRoot
  | TransformToDecimal
  | Exp
  | ArcSin
  | ArcTan
  | Sin
  | Cos
  | E -- Exponent of FP number
  | ExtractExponenent
  | Mod
  | ChangeExponent Word8
  | ShiftMantissa Word8
  | Sign
  deriving (Show)

data Operator
  = Arith ArithOperator
  | Parameter Quantity
  | LogicalOperator LogicalOperator
  | OperatorSign OperatorSign -- should this be 8 bits? not 11?? ?? ? ? ? ?
  | LoopOpen Quantity
  | LoopClose
  | NS NS.NonStandardOpcode S.Address S.Address S.Address
  | Empty
  deriving (Show)

newtype Quantity = QA {unQ :: Text} deriving (Show)
newtype OperatorSign = OS {getOperator :: BV 11} deriving (Show)

data LogicalOperator = Op
  { x :: Quantity
  , defaultOp :: OperatorSign
  , choices :: [(OperatorSign, RangeType, Quantity, Maybe Quantity)]
  }
  deriving (Show)

data RangeType
  = LeftImproper -- (-∞, a)
  | LeftImproperSemi -- (-∞, a]
  | RightImproper -- (a, ∞)
  | RightImproperSemi -- [a, ∞)
  | Interval -- (a, b)
  | SemiInterval -- (a, b]
  | SemiSegment -- [a, b)
  | Segment -- [a, b]
  deriving (Show)

data BlockV = V
  { variableAddrs :: [AddressBlock]
  , loopParameters :: [LoopParameter]
  }
  deriving (Show)

newtype Word11 = W {unWord11 :: BV 11}
  deriving (Show)

data AddressBlock = MainHead
  { blockSize :: Word11
  , blockStart :: Maybe Quantity -- ^ first quantity of block C forming the block, if any
  , heads :: NonEmpty BlockHead
  }
  deriving (Show)

data BlockHead = Head
  { a :: Word11 -- 10 bits + sign bit
  , b :: Word11
  , c :: Word11
  , vars :: NonEmpty VariableAddress
  }
  deriving (Show)

data Dir = FromStart | FromEnd
  deriving (Show)

data VariableAddress = VaInfo
  { vaName :: Text
  , param1 :: Maybe Quantity
  , param2 :: Maybe Quantity
  , param3 :: Maybe Quantity
  , offset :: Word8
  , direction :: Dir
  }
  deriving (Show)

-- | Information on i_sigma = i0 + A.j + B.k, two cells of block V:
-- | _ i0 A B
-- | _ _  j k
data LoopParameter = LP
  { lpName :: Text
  , i0 :: Maybe Quantity
  , j :: Dependence
  , k :: Maybe Dependence
  }
  deriving (Show)

-- | A.j, the dependence on a higher-order parameter j.
data Dependence = Dep
  {
    -- A vacant A is 1.
    coef :: Maybe Quantity
  , param :: Quantity
  }
  deriving (Show)

newtype Opcode = OpC {getCode :: BV 6} deriving (Show)
newtype Addr = Addr {unAddr :: BV 11} deriving (Show)

data ParameterInfo
  = InFin
      { pName :: Text
      , inP :: Quantity
      , finP :: Quantity
      }
  | CharacteristicLoop
      { pName :: Text
      , theta :: Opcode
      , inP :: Quantity
      , loopA :: Quantity
      , loopB :: Quantity
      }
  deriving (Show)

data Constant
  = Cell {cName :: Text, val :: Int}
  | Vacant {cName :: Text}
  deriving (Show)

toWord11 :: Int -> Word11
toWord11 i = W $ mkBV knownNat (fromIntegral i)

-- head addresses are not in twos complement but sign and magnitude
toStepWord11 :: Int -> Word11
toStepWord11 i
  | i < 0 = W $ mkBV knownNat (0x400 + fromIntegral (Prelude.abs i))
  | otherwise = toWord11 i

lowerOpSign :: S.OperatorSign -> OperatorSign
lowerOpSign = OS . unWord11 . toWord11 . S.fromOperatorSign

lowerProgramme :: S.ParsedProgramme -> Programme
lowerProgramme (S.P va p c k) =
  PP
    (lowerVariableAddresses va p)
    (lowerParameters p)
    (lowerConstants c)
    (lowerSchema k)
    {-
      Blocks alpha, beta, and gamma are buffers used during the compilation of loops

      the required size is dependent on the specific kind of loop as well as the amount
      of 'variable' instructions contained within. I still need to do some experimentation
      and reading to figure out the exact relation between a program and the required
      buffer size. For now I'm providing dummy values that should work in basic situations
    -}

    0
    16
    16
    16

data VAIR = VAIR
  { irName :: Text
  , irOffset :: Int
  , irSlopes :: [Int]
  , irVars :: [Char]
  }
  deriving (Show)

lowerVariableAddresses :: S.VASection -> [S.Parameter] -> BlockV
lowerVariableAddresses (S.VA blocks) params =
  V
    { variableAddrs = map lowerVariableAddressBlock blocks
    , loopParameters = lowerLoopParameters params
    }
 where
  lowerVariableAddressBlock (S.Block size start vars) = MainHead (toWord11 size) (QA <$> start) lowerHeads
   where
    lowerHeads = NL.fromList $ map lowerHead groupedVars

    lowerHead group =
      let
        [a, b, c] = take 3 $ (irSlopes $ NL.head group) ++ repeat 0
       in
        Head (toStepWord11 a) (toStepWord11 b) (toStepWord11 c) (NL.map lowerVariableAddress group)

    lowerVariableAddress (VAIR nm off _ vars) =
      let
        [p1, p2, p3] = take 3 $ (map (Just . QA . T.singleton) vars) ++ repeat Nothing
        (dir, diff) =
          if off >= 0 && off < 255
            then (FromStart, fromIntegral off)
            else
              -- counted from the last cell
              if off > (size - 255)
                then (FromEnd, fromIntegral $ size - 1 - off)
                else error "error"
       in
        VaInfo nm p1 p2 p3 diff dir

    {-
      Take the list of variable addresses m_i, i ∈ {0,.., n}, of a block M_(k) each having the form:

      m_i = A_i * x_i + B_i * y_i + C_i * z_i + D

      and group them according to the tuple (A,B,C) producing sublists with all variables that share
      the same constant parameters.
    -}

    groupedVars :: [NonEmpty VAIR]
    groupedVars =
      NL.groupBy ((==) `on` irSlopes)
        . NL.sortBy (compare `on` irSlopes)
        $ NL.map unpackVariableAddress vars

    splitConstant :: [S.SimpleExpr Char] -> ([S.SimpleExpr Char], Int)
    splitConstant eq = (vars, toInt c)
     where
      (c, vars) = partition isConstant eq
      toInt [S.SConstant i] = i
      toInt [] = 0
      toInt _ = error "omg no"
      isConstant (S.SConstant _) = True
      isConstant _ = False

    unpackVariableAddress :: (Text, S.SimpleExpr Char) -> VAIR
    unpackVariableAddress (name, eq) = VAIR name off slopes vars
     where
      ((slopes, vars), off) = unzipLeft $ splitConstant $ unwrapVA eq
      unzipLeft (vars, c) = (unzip $ map vaConstant vars, c)
      vaConstant (S.STimes (S.SConstant c) (S.SExpVar v)) = (c, v)
      vaConstant (S.STimes (S.SExpVar v) (S.SConstant c)) = (c, v)
      vaConstant (S.SExpVar v) = (1, v)

    unwrapVA :: S.SimpleExpr Char -> [S.SimpleExpr Char]
    unwrapVA (S.SAdd l r) = unwrapVA l ++ unwrapVA r
    unwrapVA l = [l]

lowerParameters = map lowerParameter
 where
  lowerParameter (S.InFin var init fin) = InFin (S.unVar var) (lowerBound (inSigma var) init) (lowerBound (finSigma var) fin)
  lowerParameter (S.Characteristic var op init a b) =
    CharacteristicLoop (S.unVar var) (comparisonCode op) (lowerBound (inSigma var) init) (lowerVariable a) (lowerVariable b)

  lowerBound _ (S.BConst c) = QA . T.pack $ show c
  lowerBound _ (S.BVar v) = lowerVariable v
  lowerBound sigma (S.BLinear _) = QA sigma

  comparisonCode S.Comparison = OpC (mkBV knownNat 0x14)
  comparisonCode S.ModuliComparison = OpC (mkBV knownNat 0x15)
  comparisonCode S.WordComparison = OpC (mkBV knownNat 0x34)

inSigma, finSigma :: S.Variable -> Text
inSigma var = S.unVar var <> T.pack "_in_sigma"
finSigma var = S.unVar var <> T.pack "_fin_sigma"

lowerLoopParameters :: [S.Parameter] -> [LoopParameter]
lowerLoopParameters params = concatMap linearBounds params
 where
  linearBounds (S.InFin var init fin) = loopParameter (inSigma var) init ++ loopParameter (finSigma var) fin
  linearBounds (S.Characteristic var _ init _ _) = loopParameter (inSigma var) init

  loopParameter sigma (S.BLinear ts) = [lowerSigma (map S.paramVar params) sigma ts]
  loopParameter _ _ = []

lowerSigma :: [S.Variable] -> Text -> [S.Term] -> LoopParameter
lowerSigma params sigma ts =
  case partitionEithers (map term ts) of
    (free, [j]) -> LP sigma (freeTerm free) j Nothing
    (free, [j, k]) -> LP sigma (freeTerm free) j (Just k)
    _ -> invalid "one or two higher-order parameters"
 where
  term (S.TQuantity (S.V v)) | isParam v = term (S.TTimes (S.C 1) v)
  term (S.TQuantity q) = Left q
  term (S.TTimes a v)
    | isParam v = Right (Dep (coefficient a) (lowerVariable v))
    | otherwise = invalid (T.unpack (S.unVar v) ++ " is not a parameter")

  freeTerm [] = Nothing
  freeTerm [S.C 0] = Nothing
  freeTerm [q] = Just (lowerQuantity q)
  freeTerm _ = invalid "more than one term i0"

  coefficient (S.C 1) = Nothing
  coefficient a = Just (lowerQuantity a)

  isParam v = v `elem` params
  invalid msg = error (T.unpack sigma ++ ": " ++ msg)

lowerSchema :: S.LogicalSchema -> [Operator]
lowerSchema (S.Loop var ls) = LoopOpen (QA $ T.singleton var) : lowerSchema ls ++ [LoopClose]
lowerSchema (S.Seq lss) = concatMap lowerSchema lss
lowerSchema (S.Assign exp var) = lowerFormula exp ++ [Arith Assign, Parameter (lowerVariable var)]
lowerSchema (S.LogicalOperator var op ranges) = [LogicalOperator (lowerLogicalOperator var op ranges)]
lowerSchema (S.OpLabel op) = [OperatorSign (lowerOpSign op)]
lowerSchema (S.Print exp) = lowerFormula exp ++ [Arith Print]
lowerSchema (S.NS op a b c) = [NS op a b c]
-- ; is a purely syntactic construct that is parsed solely for prettyprinting purposes
lowerSchema S.Semicolon = []
lowerSchema (S.CCCC v) = [NS NS.CCCC (S.Abs 0) (S.Abs 0) (S.Abs $ S.fromOperatorSign v)]
lowerSchema (S.CCCC2 w v) = [NS NS.CCCC (S.Abs 0) (S.Abs $ S.fromOperatorSign w) (S.Abs $ S.fromOperatorSign v)]
lowerSchema (S.RTC w) = [OperatorSign (lowerOpSign w), NS NS.AI (S.Abs 0x50F) (S.Abs 0x201) (S.Abs 0x201), Empty] -- 0x50F is DS 110F
lowerSchema (S.CLCC v) = [NS NS.CLCC (S.Abs 0) (S.Abs 0) (S.Abs $ S.fromOperatorSign v)]
lowerSchema S.JCC = [NS NS.JCC (S.Abs 0) (S.Abs 0) (S.Abs 0)]

lowerVariable = QA . S.unVar

lowerQuantity :: S.Quantity -> Quantity
lowerQuantity (S.C c) = QA . T.pack $ show c
lowerQuantity (S.V v) = lowerVariable v

lowerLogicalOperator :: S.Quantity -> S.OperatorSign -> [(S.OperatorSign, S.Range)] -> LogicalOperator
lowerLogicalOperator var op ranges =
  Op
    { x = lowerQuantity var
    , defaultOp = lowerOpSign op
    , choices = map lowerRange ranges
    }
 where
  lowerRange (nm, S.LeftImproperInterval r) = (lowerOpSign nm, LeftImproper, lowerQuantity r, Nothing)
  -- type 13 (x <= a)
  lowerRange (nm, S.LeftImproperSemiInterval r) = (lowerOpSign nm, LeftImproperSemi, lowerQuantity r, Nothing)
  -- type 8 (a < x)
  lowerRange (nm, S.RightImproperInterval r) = (lowerOpSign nm, RightImproper, lowerQuantity r, Nothing)
  lowerRange (nm, S.RightImproperSemiInterval r) = (lowerOpSign nm, RightImproperSemi, lowerQuantity r, Nothing)
  -- type 19 (a < x < b)
  lowerRange (nm, S.Interval l r) = (lowerOpSign nm, Interval, lowerQuantity l, Just (lowerQuantity r))
  -- type 18 (a < x <= b)
  lowerRange (nm, S.SemiInterval l r) = (lowerOpSign nm, SemiInterval, lowerQuantity l, Just (lowerQuantity r))
  -- type 3 (a <= x < b)
  lowerRange (nm, S.SemiSegment l r) = (lowerOpSign nm, SemiSegment, lowerQuantity l, Just (lowerQuantity r))
  -- type 2 (a <= x <= b)
  lowerRange (nm, S.Segment l r) = (lowerOpSign nm, Segment, lowerQuantity l, Just (lowerQuantity r))

lowerExp :: S.SchemaExpr -> [Operator]
lowerExp (S.Times l r) = lowerExp l ++ [Arith Times] ++ lowerExp r
lowerExp (S.Add l r) = lowerExp l ++ [Arith Plus] ++ lowerExp r
lowerExp (S.Minus l r) = lowerExp l ++ [Arith Minus] ++ lowerExp r
lowerExp (S.Div l r) = lowerExp l ++ [Arith Colon] ++ lowerExp r
lowerExp (S.Primitive var) = [Parameter $ lowerQuantity var]
lowerExp (S.Form v) = [Arith TransformToDecimal, Parameter (lowerQuantity v)]
lowerExp (S.Mod v) = Arith Mod : lowerExp v
lowerExp (S.Sqrt v) = Arith SquareRoot : lowerExp v
lowerExp (S.Cube v) = lowerExp v ++ [Arith Cube] -- x^3 is written after its operand
lowerExp (S.Square v) = lowerExp v ++ [Arith Square]
lowerExp (S.Sign v) = Arith Sign : lowerExp v
lowerExp (S.Cot v) = Arith Cotan : lowerExp v
lowerExp (S.Cos v) = Arith Cos : lowerExp v
lowerExp (S.ChangeExp n v) = Arith (ChangeExponent (fromIntegral n)) : lowerExp v
lowerExp (S.ShiftMant n v) = Arith (ShiftMantissa (fromIntegral n)) : lowerExp v
lowerExp (S.Paren v) = [Arith LParen] ++ lowerExp v ++ [Arith RParen]

-- | Groups runs of k >= 2 parentheses into one multiple parenthesis (02 k or 06 k).
lowerFormula :: S.SchemaExpr -> [Operator]
lowerFormula = groupParens . lowerExp
 where
  groupParens (Arith LParen : rest) = runOf isL NLParen LParen rest
  groupParens (Arith RParen : rest) = runOf isR NRParen RParen rest
  groupParens (o : rest) = o : groupParens rest
  groupParens [] = []

  runOf p multiple single rest =
    let (more, rest') = span p rest
        k = 1 + length more
     in (if k == 1 then Arith single else Arith (multiple (fromIntegral k))) : groupParens rest'

  isL (Arith LParen) = True
  isL _ = False
  isR (Arith RParen) = True
  isR _ = False

lowerConstants = map lowerConstant
 where
  lowerConstant (S.SConstant i) = Cell (T.pack $ show i) i
  lowerConstant (S.SExpVar v) = Vacant $ T.singleton v
