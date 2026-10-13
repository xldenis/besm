{-# LANGUAGE BinaryLiterals #-}
{-# LANGUAGE RecursiveDo #-}

module Besm.PP3 where

import Besm.Assembler.Monad
import Besm.Assembler.Syntax

import qualified Data.Bits as B

header = Unknown "programme header table" `offAddr` 6 -- This should be cell 7

counterKlast = header `offAddr` 5


{-

  The third part of the programming programme contains approximately 450
  instructions and 30 constants and consists of four blocks, functioning in
  succession one after the other: the block for forming relative addresses
  (I-PP-3), the block for distributing the store (OO-PP-3), the block for
  assigning true addresses (III-PP-3) and the block for printing information
  (IV-PP-3). The functioning of PP-3 is organized by a small master programme
  (MP-3), containing also the standard sub-routine for printing instructions in
  reference to them by the instruction found in cell 0001. This sub-routine is
  taken from the library of standard programmes and therefore its description
  will not be presented here.

  During the functioning of PP-3 the store contains MP-3 and one of four
  blocks of PP-3, called up when necessary, since the PP can engage not more
  than 256 cells of IS. Information on the problem in standard position is
  stored in IS completely. At the termination of functioning of PP-3 the
  finished programme is found on MD-1.

  PP-3 realizes the third stage of function of the programming algorithm(S 19)
  and functions in the following manner (Fig 15).

  NOTE: Since I don't want to implement hot-swapping of drums (which would
  likely have been performed on the real besm), I'm instead storing PP-3 on MD-3
-}
mp3 = do
  pinned "header" "programme header table" (Size 15)
  pinned "prog" "programme" (Size 750)
  {-
    Op. 1 of MP-3 reads the programme block I-PP-3 from MD-4 and transfers
    control to it. The block I-PP-3 changes the codes of the operator numbers
    in the instructions to the relative addresses of the first instructions of
    these operators, eliminates the open-parentheses of loops from the
    programme and signs of operator numbers and changes the relative address of
    the instructions in correspondence with these.
  -}
  operator 1 $ do
    readMD 3 (ProcStart "I-PP-3") (ProcEnd "I-PP-3") (ProcStart "I-PP-3")
    cccc (Procedure "I-PP-3" (op 1))
    chain (op 2)

  {-
    Op. 2 reads from MD-4 the programme of block II-PP-3 and transfers control
    to it. The block II-PP-3 carries out distribution of the store,determining
    the final location of the storage blocks employed in the solution of the
    programme and calculates the corrections which must be added to the codes
    of quantities to obtain their true addresses.
  -}
  operator 2 $ do
    readMD 3 (ProcStart "II-PP-3") (ProcEnd "II-PP-3") (ProcStart "II-PP-3")
    cccc (Procedure "II-PP-3" (op 1))
    chain (op 3)

  {-
  Op. 3 reads from MD-4 the programme of block III-PP-3 and transfers
  control to it. The block III-PP-3 carries out assignment of true
  addresses.
  -}
  operator 3 $ do
    readMD 3 (ProcStart "III-PP-3") (ProcEnd "III-PP-3") (ProcStart "III-PP-3")
    cccc (Procedure "III-PP-3" (op 1))
    chain (op 4)
  {-
  Op. 4 reads from MD-4 the programme of block IV-PP-3 and transfers
  control to it. The block IV-PP-3 prints information on the storage
  distribution, prints programme components and constants relating to them,
  composes the programme and the constants in accordance with the
  distribution of the store and writes them on MD-1, completing by this the
  functioning of the PP.
  -}
  operator 4 $ do
    readMD 3 (ProcStart "IV-PP-3") (ProcEnd "IV-PP-3") (ProcStart "IV-PP-3")
    cccc (Procedure "IV-PP-3" (op 1))
    stop

  -- print routine
  operator 5 $ do
    chain (op 6)
  operator 6 $ do
    retRTC

printEntry_039c = Procedure "MP-3" (op 6) -- should be op 5
printSubroutine_03a4 = Procedure "MP-3" (op 6)


{-
  In the description of the functioning of PP-3 it is necessary to consider the two positions of blocks in the store: standard and "final", ie that which they are to have in correspondence with which position is under consiteration the characteristics of the block locations in their final positions will be denoted by an asterisk. Thus for example 𝜎*f denotes the last cell of block 𝜎 in its final position in the store in distinction to 𝜎f, denoting hte same characteristic in the standard position of block 𝜎.
-}

{-
  Block for the formation of relative addresses

  The block I-PP-3 consists of the basic programme (operators 1-33) and four sub-routines:
    the sub-routines for forming relative addresses (operators 34-38),
    the sub-routine for changing relative addresses (operators 39- 45),
    the sub-routine for selecting instructions from block K (op. 46)
    and the sub-routine for transferring instructions to block K (op. 47).

  The first part of the basic programme (operators 1-13) carries out the
  substitution in the instructions of the operator numbers by the relative
  addresses of the first instructions of the operators with the given
  numbers. Operators 1-13 organize the sequence of selection of programme
  instruction addresses and return of instructions wit changed addresses to
  the programme. The direct testing of addresses and the substitution of
  operator numbers by relative addresses is realized by the sub-routine for
  forming relative addresses.
-}

-- Probably a shared counter?
pp3_1 = do
  extern "programme header table"
  -- Should be shared with PP-2 (pinned)
  counterK <- global "k" Cell
  counterK' <- local "trueAddresses" Cell -- might be a global
  cellA <- local "A" Cell
  cellC <- local "C" Cell

  currentInstr <- local "currentInstr" Cell

  counterK' <- local "counterK'" Cell
  fetchK <- local "fetchK" Cell
  k0A1 <- global "K0 in A1" Cell
  delta <- local "delta" Cell
  target <- local "target" Cell
  start <- local "start" Cell
  local "I-PP-3 deltaK" Cell
  let finalK = counterKlast

  -- op codes of Ma and Mb
  maCode <- local "Ma code" (Val 0x16)
  mbCode <- local "Mb code" (Val 0x17)

  -- Probably need to make cellA global for this to work
  selTemplate <- local "sel_template" (Template $ TN (Absolute 1) currentInstr UnNormalized)
  transTemplate <- local "trans_template" (Template $ TN currentInstr (Absolute 1) UnNormalized)
  -- masks for replacing one address of an instruction
  local "all-but-third" (Raw $ 0b11_1111 `B.shift` 33 B..|. 0b1_11_1111_1111 `B.shift` 22 B..|. 0b1_11_1111_1111 `B.shift` 11)
  local "all-but-first" (Raw $ 0b11_1111 `B.shift` 33 B..|. 0b1_11_1111_1111 `B.shift` 11 B..|. 0b1_11_1111_1111)
  local "all-but-second" (Raw $ 0b11_1111 `B.shift` 33 B..|. 0b1_11_1111_1111 `B.shift` 22 B..|. 0b1_11_1111_1111)

  scanTemplate <- local "scanTemplate" (Template $ TN (Absolute 1) fetchK UnNormalized)
  local "transferTemplate" (Template $ TN zero (var "fetchK") UnNormalized)

  local "B" Cell

  local "0200"   (Raw $ unsafeFromBesmAddress "0200")
  local "1200"   (Raw $ unsafeFromBesmAddress "1200")
  local "1000"   (Raw $ unsafeFromBesmAddress "1000")
  local "0100"   (Raw $ unsafeFromBesmAddress "0100")
  local "019F"   (Raw $ unsafeFromBesmAddress "019F")
  -- todo: derive P0* from the header table
  p0final <- local "P0*" (Raw 0xF)


  let vf = header `offAddr` 1
  let cf = header `offAddr` 3
  let k0 = header `offAddr` 4
  {-
  Op. 1 sends K0 to counter K, in which is fixed the address of the last instruction selected from block K.
  -}
  operator 1 $ do
    shift k0 (left 22) k0A1
    ai selTemplate k0A1 (op 46)  -- Form selection command
    -- transfer beginning at K0 + 1
    ai transTemplate k0 (op 47)  -- Form transmission command
    tN' k0 counterK
    chain (op 2)

  {-

  Op. 2 selects the next instruction in block K and adds unity to counter K.
  -}
  operator 2 $ do
    clcc (op 46)
    ai counterK one counterK
    chain (op 3)
  {-
  Op. 3 determines the case where open-parentheses of the loop or the sign of
  an operator number have been selected, transferring control to op. 12.

  Loop markers and operator signs have opcode 0 (stripped by PP1).
  -}
  operator 3 $ mdo
    tExp currentInstr cellC
    comp zero cellC (op 4) next
    next <- compMod currentInstr one (op 4) (op 12)
    pure ()
  {-

  Op. 4 in the case of selection of instructions Ma or Mb transfers control
  immediately to op. 10 since in theses instructions the first two addresses
  are not examined.
  -}

  operator 4 $ mdo
    comp cellC maCode (op 5) next
    next <- comp mbCode cellC (op 5) (op 10)
    pure ()

  {-
  Op. 5 determines the first address of the instruction and shifts it to the
  third address of the standard cell A.
  -}
  operator 5 $ do
    bitAnd currentInstr firstAddr cellA
    shift' cellA (right 22) cellA
    chain (op 6)
  {-

  Op. 6 examines the extracted address.
  ----
  what??
  -}
  operator 6 $ do
    clcc (op 34)
    chain (op 7)

  {-

  Op. 7 sets the tested first address in the instruction and extracts the second address from the latter, shifting it to the third address of cell A.

  -}
  operator 7 $ do
    shift' cellA (left 22) cellA
    bitAnd currentInstr (var "all-but-first") currentInstr
    ai currentInstr cellA currentInstr
    bitAnd currentInstr secondAddr cellA
    shift cellA (right 11) cellA
    chain (op 8)
  {-

  Op. 8 tests the selected address.

  -}
  operator 8 $ do
    clcc (op 34)
    chain (op 9)

  {-

  Op. 9 sets the selected second address in the instruction.

  -}
  operator 9 $ do 
    shift cellA (left 11) cellA
    bitAnd currentInstr (var "all-but-second") currentInstr
    ai currentInstr cellA currentInstr
    chain (op 10)
  {-

  Op. 10 extracts the third address of the instruction and sets it in cell A.

  -}
  operator 10 $ do
    bitAnd currentInstr thirdAddr cellA
    chain (op 11)
  {-

  Op. 11 tests the selected address and then sets it in the instruction.

  -}
  operator 11 $ do
    clcc (op 34)
    bitAnd currentInstr (var "all-but-third") currentInstr
    ai currentInstr cellA currentInstr
    chain (op 12)
  {-

  Op. 12 transfers the instruction back to block K.

  -}
  operator 12 $ do
    clcc (op 47)
    chain (op 13)

  {-

  Op. 13 transfers control to op. 2 if all instructions from block K have not been examined.

  -}
  operator 13 $ do
    ai (op 46) oneFirstAddr (op 46)
    ai (op 47) one (op 47)
    comp (counterK) (counterKlast) (op 2) (op 14)
  {-

  Operators 14-25 realize change in relative address, connected with elimination from the programmme of open-parentheses and signs of operator numbers. For this a special sub-routine  (operators 39-45) examines the addresses of instructions and for each relative address Δ calculates the number n of the open-parentheses of loops and signs of operator numbers located in the programme between the instruction having the given relative address Δ and the instruction in which this address is encountered. The number n obtained is the n subtracted from the absolute magnitude of Δ.

  -}

  {-

  Op. 14 sends K0 to counter K.

  -}
  operator 14 $ do
    -- reset the selection and transfer instructions to K0 + 1
    ai selTemplate k0A1 (op 46)
    ai transTemplate k0 (op 47)
    tN' k0 counterK 
    chain (op 15)
  {-

  Op. 15 selects the next instruction from the block K and adds unity to counter K.

  -}
  operator 15 $ do 
    clcc (op 46)
    ai counterK one counterK
    chain (op 16)
  {-

  Op. 16, in the case of selection of instructions Ma and Mb transfers control to op. 22 since in these instructions the relative addresses may be located only in the third address.

  -}
  operator 16 $ mdo 
    tExp currentInstr cellC
    comp cellC maCode (op 17) next
    next <- comp mbCode cellC (op 17) (op 22)
    pure ()
  {-

  Op. 17 extracts the first address of the instruction and sends it to the third address of the standard cell A.

  -}
  operator 17 $ do
    empty
    empty
    empty
    bitAnd currentInstr firstAddr cellA
    shift' cellA (right 22) cellA
    empty
    chain (op 18) 
  {-

  Op. 18 examines the extracted address.

  -}
  operator 18 $ do
    clcc (op 39)
    chain (op 19)
  {-

  Op. 19 sets the tested address in the instruction, extracts the second address and sends it to the third address of cell A.

  -}
  operator 19 $ do
    shift' cellA (left 22) cellA
    empty
    bitAnd currentInstr (var "all-but-first") currentInstr
    ai currentInstr cellA currentInstr
    bitAnd currentInstr secondAddr cellA
    shift cellA (right 11) cellA
    chain (op 20)
  {-

  Op. 20 tests the extracted address.

  -}
  operator 20 $ do
    clcc (op 39)
    chain (op 21)
  {-

  Op. 21 sends the tested address to the instruction.

  -}

  operator 21 $ do
    shift cellA (left 11) cellA
    bitAnd currentInstr (var "all-but-second") currentInstr
    ai currentInstr cellA currentInstr
    chain (op 22)
  {-

  Op. 22 extracts the third address of the instruction, sending it to cell A.

  -}
  operator 22 $ do
    bitAnd currentInstr thirdAddr cellA
    chain (op 23)
  {-

  Op. 23 tests the extracted address.

  -}
  operator 23 $ do
    clcc (op 39)
    chain (op 24)
  {-

  Op. 24 sends the tested address to the instruction and transfers the instruction back to block K.

  -}
  operator 24 $ do
    bitAnd currentInstr (var "all-but-third") currentInstr
    ai currentInstr cellA currentInstr
    clcc (op 47)
    chain (op 25)
  {-

  Op. 25 transfers control to op. 15 if all instructions in block K have not been examined.

  -}
  operator 25 $ do
    ai (op 46) oneFirstAddr (op 46)
    ai (op 47) one (op 47)
    comp counterK counterKlast (op 15) (op 26)
  {-

  Operators 26 - 33 remove open-parentheses of loops and the signs of operator numbers from the assembled programme. Printing of information on the constructed programme takes place this time. The open-parentheses of loops are printed and the signs of operator numbers, in the third addresses of which is first place d the true address of the first instruction of the loop (for open-parentheses) or the true address of the first instruction of the operator (for signs of operator numbers).

  -}
  {-

  Op. 26 calculates the true initial K_1* of the programme and sets it in a special counter in which, at the moment of selection from the programme of the open-parentheses of a loop or the sign of an operator number, will be the true address of the following instruction.

  -}
  operator 26 $ do
    -- K0* = P0* + C_f - V_f, K1* = K0* + 1
    sub' cf vf (var "trueAddresses")
    add' (var "trueAddresses") p0final (var "trueAddresses")
    sub' (var "trueAddresses") k0 (var "I-PP-3 deltaK")
    ai (var "trueAddresses") one (var "trueAddresses")
    ai selTemplate k0A1 (op 46)
    ai transTemplate k0 (op 47)
    tN' k0 counterK
    chain (op 27)
  {-

  Op. 27 selects the next instruction of the programme from block K.

  -}
  operator 27 $ do 
    clcc (op 46)
    ai counterK one counterK
    chain (op 28)

  {-

  Op. 28 transfers control to op. 29 if an instruction has been selected to op. 30 if the open-parentheses of a loop or the sign of an operator number has been selected.

  Loop markers and operator signs have opcode 0 (stripped by PP1).
  -}
  operator 28 $ mdo
    -- marker test
    tExp currentInstr cellC
    comp zero cellC (op 29) next
    next <- compMod currentInstr one (op 29) (op 30)
    pure ()
  {-

  Op. 29 sends the instruction back to the programme and adds unity to the special counter of true instruction addresses.

  -}
  operator 29 $ do
    clcc (op 47)
    ai (op 47) one (op 47)
    ai (var "trueAddresses") one (var "trueAddresses")
    chain (op 32)
  {-

  Op. 30 sets in the third address of the open-parentheses of the loop or the sign of the operator number the true addresses of the following instruction.

  -}
  operator 30 $ do 
    bitAnd currentInstr (var "all-but-third") currentInstr
    ai currentInstr (var "trueAddresses") currentInstr
    chain (op 31)
  {-

  Op. 31 prints the open-parentheses of the loop or the operator number sign.

  -}
  operator 31 $ do
    callRtc printSubroutine_03a4 printEntry_039c
    chain (op 32)
  {-

  Op. 32 transfers control to op. 28  if all instructions of the programme have not been examined.

  -}
  operator 32 $ do
    ai (op 46) oneFirstAddr (op 46)
    comp counterK counterKlast (op 27) (op 33)
  {-

  Op. 33 calculates and sets the cell 000C the new value of K_f, changed through elimination of the open-parentheses of loops and signs of operator numbers.

  -}
  operator 33 $ do
    --  K_f = (K' + ΔK) - ΔK - 1
    sub' (var "trueAddresses") (var "I-PP-3 deltaK") counterKlast
    sub' counterKlast one counterKlast
    cccc (Procedure "MP-3" (op 2)) 

  {-

  Op. 34-48 constitute a sub-routine for the formulation of relative addresses.

  -}
  {-

  Op. 34 transfers control to op. 35 if the number of an operator is in standard cell a.

  -}
  operator 34 $ mdo
    -- operator numbers are coded 0100-019F
    comp cellA (var "0100") exit next
    next <- comp (var "019F") cellA exit (op 35)
    exit <- jcc
    pure ()
  {-

  Op.  35 shifts the numbers of the operators to the first address and sets K_1 in the special counter K'.

  -}
  operator 35 $ do
    shift' cellA (left 22) cellB
    empty
    ai scanTemplate k0A1 (op 36)
    ai k0 one counterK'
    chain (op 36)
  {-

  Op. 36 elects the next instruction from block K. beginning with the first instruction and adds unity to counter K'.

  -}
  operator 36 $ mdo
    transfer <- empty
    ai transfer oneFirstAddr transfer
    ai counterK' one counterK'
    chain (op 37)
  {-

  Op. 37 repeats op. 36 until the sign of the given operator number is selected.

  -}
  operator 37 $ mdo
    comp fetchK cellB (op 36) next
    next <- comp cellB fetchK (op 36) (op 38)
    pure ()

  {-

  Op. 38 obtains the code of the relative address equal to 0200 + |(C.K') - (C.K)| for the positive relative address and 1200 + |(c.K') - (c.K)| for negative.

  -}
  operator 38 $ do
    -- Δ = (c.K') - (c.K), its sign moved to the 11th place of A3
    sub' counterK' counterK cellA
    shift cellA (left 22) cellA
    shift' cellA (right 22) cellA
    empty
    ai cellA (var "0200") cellA
    jcc
  {-

  Operators 39 - 45 constitute the sub-routine changing the relative addresses.

  -}
  {-

  Op. 39 transfers control to op. 40 if a relative address is in standard cell A.


  todo: add loop making code
  -}
  operator 39 $ mdo
    comp cellA (var "0200") exit cont
    cont <- comp cellA (var "1000") (op 40) cont2
    cont2 <- comp cellA (var "1200") exit (op 40)
    exit <- jcc 
    pure ()
  {-

  Op. 40 clears counter K' and standard cell B.

  -}
  operator 40 $ mdo
    sub' cellA (var "0200") delta
    shift' delta (left 22) delta
    empty
    shift delta (right 22) delta
    add' counterK delta target
    shift counterK (left 22) start
    comp counterK target common backward
    backward <- block $ do
      shift target (left 22) start
      chain common
    common <- block $ do
      ai (var "transferTemplate") start (op 41)
      tMod' delta delta
      tN' zero counterK'
      tN' zero cellB
      chain (op 41)
    pure ()
  {-

  Op. 41 selects the next instruction from the part of the programme located between the instruction with the given relative address and the instruction containing this relative address and adds unity to counter K'.

  -}
  operator 41 $ do
    empty
    ai counterK' one counterK'
    tExp fetchK cellC
    chain (op 42)
  {-

  Op. 42 determines the case of selection of an open-parenthesis of a loop or the sign of an operator number, transferring control to op. 43

  -}
  operator 42 $ mdo
    -- marker test
    comp zero cellC (op 44) next
    next <- compMod fetchK one (op 44) (op 43)
    pure ()
  {-

  Op. 43 which adds 1 to cell B.

  -}
  operator 43 $ do
    ai cellB one cellB
    chain (op 44)
  {-

  Op. 44, comparing the indications of counter K' with the absolute magnitude Δ of the relative address, repeats the functioning of operators 41-43 Δ times.

  -}
  operator 44 $ do
    ai (op 41) oneFirstAddr (op 41)
    comp counterK' delta (op 41) (op 45)

  {-

  Op. 45 forms the new value of the absolute magnitude of the relative address, equal to Δ - (B).

  -}
  operator 45 $ do
    sub' cellA cellB cellA
    jccChain (op 46)
  {-

  Op. 46 is the sub-routine for selecting instructions from block K.
  
  todo: make self-incrementing?
  -}
  operator 46 $ do
    empty
    jcc
  {-

  Op. 47 is the sub-routine for transferring instructions to block K.

    todo: make self-incrementing?
    todo: this writes into the compiler's program. This means the destination must be wrong

  -}
  operator 47 $ do
    empty
    jcc

{-

  Storage Distribution Block

  In accordance with the diagram on page 70 the final distribution of the store appears as follows: parameter counters (block ), constants and variable quantities (block C), programme (block K), constants for the programme (block \ɣ), block O, M and, finally the working cells (block R). For each of these seven blocks M^i the storage distribution block (II-PP-3) forms the following quantities: M_O^i*, the address of the cell directly before the block, Mbar^i, the extent of the block and M_f*^i, the address of the last cell of the block (we note that M_f*^i = M_o^(i + 1). Then the corrections to the codes of quantities are calculated: Δ C, the correction for obtaining the true addresses of constants and variable quantities from the block C and the parameter counters, Δ K, the correction for obtaining the true addresses of programme instructions Δɣ, the correction for obtaining the true addresses of constants from block ɣ and Δ R, the correction for obtaining the true addresses of working cells.

  In addition, the block II-PP-3 carries out transformation of information on variable addresses in the block V and prints information on the variable addresses in the block V and the positions of the blocks M^i in the store. The third address of the first cell of M^i is placed in each "main head" with information on storage blocks M^i (i = 1..l); the "main head" itself with the eliminated operation code are printed in the form of an instruction. In each line of information about a variable address relating to the storage block M^i (i = 1..l), the magnitude of the block M^i is set in the first address while in the second address , the address of its start M*_l^i.
  These data will be utilized in forming the initial values of variable addresses during the period of functioning of block III-PP-3.
  the scheme of block II-PP-3 is represented in Fig. 17.
-}
pp3_2 = do
  extern "programme header table"
  extern "programme"

  -- Working cells and variables
  cell_03F0 <- local "03F0" Cell  -- Standard working cell
  cell_0001 <- local "0001" Cell  -- Standard working cell
  -- cell_0004 <- local "0004" Cell  -- M_1^(i+1)* counter

  -- Constants
  pBar <- global "Pbar" Cell      -- 03E1
  cBar <- global "Cbar" Cell       -- 03E2
  kBar <- global "Kbar" Cell       -- 03E3
  gammaBar <- global "gammaBar" Cell  -- 03E4


  -- c0 <- local "C0" Cell       -- 03EA (also Ko)

  -- hrrmmm 
  m1 <- local "M1" Cell          -- M^(1)
  o  <- local "O" Cell           -- 03E5

  deltaC <- global "deltaC" Cell  -- 03F7
  deltaK <- global "deltaK" Cell  -- 03F8
  deltaGamma <- global "deltaGamma" Cell  -- 03F9
  deltaRPD <- extern "deltaR"      -- 03FA

  fetchCounter <- local "fetchCounter" Cell  -- 03FD
  cellA <- local "cellA" Cell    -- 03FB
  cellB <- local "cellB" Cell    -- 03FE

  -- Constants from transcription
  -- local "0x18" (Raw 0x18)


  -- +------+----------------------------------------------+
  -- | Cell | Purpose                                      |
  -- |------|----------------------------------------------|
  -- | 0007 | Number of cells in block 0                   |
  -- | 0008 | Address of last cell in block V              |
  -- | 0009 | Address of first cell in block C             |
  -- | 000A | Address of last cell in block C              | 
  -- | 000B | Address of first cell in block K minus 1     |
  -- | 000C | Address of last cell in block K              |
  -- | 000D | Address of first cell in block gamma minus 1 |
  -- | 000E | Address of first cell in block alpha minus 1 |
  -- | 000F | Address of first cell in block beta minus 1  |
  -- +------+----------------------------------------------+

  global "final-header" (Size 9)

  let c0final = var "final-header"             -- 03E9
  let k0final = var "final-header" `offAddr` 1 -- 03EA (also T0)
  let gamma0final = var "final-header" `offAddr` 2 -- 03EB (also F0)
  let o0final = var "final-header" `offAddr` 3 -- 03EC (also M0)
  let m0final = var "final-header" `offAddr` 4 -- 03ED
  let r0final = var "final-header" `offAddr` 5 -- 03EE
  let rffinal = var "final-header" `offAddr` 6 -- 03EF

  local "const_0337" (Val 31)  -- Value 31 for comparison (2^5,F8)
  local "0x3FF" (Raw 0x03FF)  -- Value 03F0 for comparison
  local "const_033A" (Raw 0x01000000FF) -- -2^0,000000FF
  -- 2^1,11111111: print flag
  local "const_033C" (Raw 0x0211111111)
  -- R_0
  local "const_033B" (Raw $ unsafeFromBesmAddress "11EF")

  local "const_0339" Cell
  local "mBar" Cell -- as far as i can tell this is *never* used again (unless its copied as part of an Ma / Mb???)
  local "const_03E7" Cell -- as far as i can tell this is never used again... highly sus 

  -- standard cell 0005: code of the last engaged working cell
  let cell_0005 = header `offAddr` (-2)

  -- 0334: ,TN 0010 03F0
  fetchTemplate <- local "fetchTemplate" (Template $ TN (var "programme") cell_03F0 UnNormalized)
  returnTemplate <- local "returnTemplate" (Template (TN cellB (var "programme") UnNormalized))
  counterTemplate <- local "counterTemplate" (Raw 0xF)

  {-
    Op 1. calculates Pbar, Cbar, Kbar, ɣbar Obar and C_0*, K_0*, ɣ_0*, O_0*, M_0*
  
    Pbar = C_1 - V_f 
    Cbar = C_f - C_1 + 1
    Kbar = K_f - K_0
    gammaBar = ?? - gamma_0
    0bar = ??? 
    bar indicates magnitude
  -}
  let c1 = header `offAddr` 2 -- 0009
  let vf = header `offAddr` 1 -- 0008
  let cf = header `offAddr` 3 -- 000a
  let k0 = header `offAddr` 4 -- 000b
  let kf = header `offAddr` 5 -- 000c
  let gamma0 = header `offAddr` 6
  let oBar = header

  {-
    Final layout:
    - Block P
    - Block C (starts at 0x10)
    - Block K
    - Block Gamma
    - ....
  -}

  operator 1 $ do
    -- header = 0007: c1 = 0009, vf = 0008, cf = 000A, k0 = 000B, kf = 000C, gamma0 = 000D, 0006 = γ_c
    -- /Pₓ +1 /  - P₀  =P+1
    sub' c1 vf (var "0001")
    -- P
    sub' (var "0001") one pBar
    -- C₀* = P₀* + P̄
    add' pBar counterTemplate c0final
    -- Cₓ - P₀ =C+P=Cₓ=Ko
    sub' cf vf k0final

    -- (C+P) -P = C
    sub' k0final pBar cBar
    -- K₀* = P₀* + P̄ + C̄
    add' k0final counterTemplate k0final
    -- K = Kₓ - K₀
    sub' kf k0 kBar
    -- γbar = γ_c - γ_0
    sub' (header `offAddr` (-1)) gamma0 gammaBar
    -- 0 constant
    tN' oBar o
    -- (P+C) + K = Kₓ =Gamma₀*
    add' k0final kBar gamma0final
    -- (P+C + K) + Gamma = Gammaₓ = 0₀
    add' gamma0final gammaBar o0final
    -- (P+C+K+F) +0 = 0ₓ = M₀
    add' o0final o m0final
    -- M₀+1 = M₁ = M⁽¹⁾
    add' m0final one m1
    chain (op 2)

  {-
    Op. 2 calculates the correction Δ C, forms the instructions for processing the block V
    and prints a number of special form, which denotes that immediately after it on the tape
    will be printed information on the storage blocks.
  -}
  operator 2 $ do
    -- ΔC = P₀* - V_f
    sub' counterTemplate vf deltaC
    -- ΔС with order 31
    addE' deltaC (op 9) (var "const_0339")
    -- Loading fetch command from array П
    tN' fetchTemplate (op 3)
    -- Loading return command to array П
    tN' returnTemplate (op 15)
    -- Fetch counter from array П to initial position /П₀/
    tN' counterTemplate fetchCounter
    -- Print information flags about memory arrays
    pN' (var "const_033C")
    pN' (var "const_033C")
    chain (op 3)

  {-6
    Op. 3 selects the next line of information of block V.
  -}
  operator 3 $ do
    -- Fetch from array П to 03F0 (template filled in)
    empty
    -- +1 to fetch counter
    ai fetchCounter one fetchCounter
    -- Extraction of order x
    tExp cell_03F0 cell_0001
    chain (op 4)

  {-
    Op. 4 tests the selected line, transferring control to op. 5 if a "main head"
    has been selected for the next block M^i (i = 1.. l).
  -}
  operator 4 $ do
    -- 31 ≥ℐ? NO - op 14
    comp cell_0001 (var "const_0337") (op 14) (op 5)

  {-
    Op. 5 extracts the third address of the "main head".
  -}
  operator 5 $ do
    -- Extraction of Az
    bitAnd cell_03F0 thirdAddr cell_0001
    chain (op 6)

  {-
    Op. 6 compares the extracted address with zero. If it is not equal to zero this denotes
    that the corresponding block M^i relates to the group of constants from block C.
    In this case op. 10 functions.
  -}
  operator 6 $ do
    -- Start assigned to array? YES - op 10
    comp zero cell_0001 (op 10) (op 7)

  {-
    Op. 7 sets M_l^i* in the third address of the "main head" and calculates M_l^(i+1)* = M_l^i* +Mbar^i.
  -}
  operator 7 $ do
    -- Next М₁⁽ⁱ⁾ in Az /start assigned to array М⁽ⁱ⁾
    ai cell_03F0 m1 cell_03F0
    -- Extraction of А₂ /size of array М⁽ⁱ⁾/
    bitAnd cell_03F0 secondAddr cell_0001
    -- А₂ to Ae
    shift cell_0001 (right 11) cell_0001
    -- М₁⁽ⁱ⁺¹⁾ = М₁⁽ⁱ⁾ + М⁽ⁱ⁾
    ai m1 cell_0001 m1
    chain (op 8)

  {-
    Op. 8 compares M_1^(i+1)* with 03FF.
  -}
  operator 8 $ do
    comp m1 (var "0x3FF") (op 11) (op 9)

  {-
    Op. 9 is a check stop for M_l^(i+1)* > 03FFF.
  -}
  operator 9 $ do
    -- Control stop
    rawStop zero zero (Absolute 0x13FF)

  {-
    Op. 10 obtains the true address M_l^i*, adding Δ C to the third address of the "main head".
  -}
  operator 10 $ do
    -- Decrease array start from constants by ΔС
    add' cell_03F0 (var "const_0339") cell_03F0
    chain (op 11)

  {-
    Op. 11 eliminates the operation code in the "main head".
  -}
  operator 11 $ do
    -- Separation of operation code
    bitAnd cell_03F0 negAddrModifConstant cell_0001
    chain (op 12)

  {-
    Op. 12 prints information on the current block M^i.
  -}
  operator 12 $ do
    -- Print information about array :М⁽ⁱ⁾
    -- part of mp-3
    callRtc printSubroutine_03a4 printEntry_039c
    empty
    chain (op 13)

  {-
    Op. 13 sets Mbar^i in the first address and M_l^i* in the second address of a certain
    working cell for arranging these quantities in the line of information on the variable
    addresses relating to the block M^i.
  -}
  operator 13 $ do
    -- Shift header to А₁ and А₂ for placement in forward address info
    shift cell_0001 (left 11) cellA
    cccc (op 15)
    empty -- ???
    chain (op 14)

  {-
    Op. 14 sets Mbar^i in the first address of this line and in the second address M_l^i*,
    leaving the magnitude of the shift delta of the variable address in the third address,
    and the sign of the shift in the eleventh place of the first address.
  -}
  operator 14 $ do
    -- Extraction of information about forward address shift
    bitAnd cell_03F0 (var "const_033A") cellB
    -- The size and start of the array is loaded into the forward address info
    ai cellB cellA cellB
    chain (op 15)

  {-
    Op. 15 transfers the processed line of information back to block V.
  -}
  operator 15 $ do
    empty
    chain (op 16)

  {-
    Op. 16 carries out modification of the selection instruction address and the arrangements
    in op. 3 and op. 15.
  -}
  operator 16 $ do
    -- Counter of fetch command from array Г
    ai (op 3) oneFirstAddr (op 3)
    -- Counter of return command to array П
    ai (op 15) one (op 15)
    chain (op 17)

  {-
    Op. 17 repeats the functioning of operators 3-16 for all lines of the block V.
  -}
  operator 17 $ do
    -- Fetch counter < Пk ? YES - op 3
    comp fetchCounter vf (op 3) (op 18)

  {-
    Op. 18 forms Mbar, R_O*, Rbar and R_f*.
  -}
  operator 18 $ do
    -- R_0* = M_1^(l+1)* - 1 and M̄ = R_0* - M_0*
    sub' m1 one r0final
    sub' r0final m0final (var "mBar")
    -- R̄ = [0005] - r and R_f* = R_0* + R̄
    sub' cell_0005 (var "const_033B") (var "const_03E7")
    add' r0final (var "const_03E7") rffinal
    chain (op 19)

  {-
    Op. 19 compares R_f* with 03FF
  -}
  operator 19 $ do
    comp (var "0x3FF") rffinal (op 20) (op 21)

  {-
    Op. 20 is a check stop for R_f* > 03FF.
  -}
  operator 20 $ do
    -- Control stop
    stop

  {-
    Op. 21 calculates the corrections Δ ɣ, Δ R, Δ K.
  -}
  operator 21 $ do
    -- ΔГ = Г₀* - ɣ₀
    sub' gamma0final gamma0 deltaGamma
    -- Δ(P/d) = (P/ya)₀ - (P/ya)₀ old
    sub' r0final (var "const_033B") deltaRPD
    -- ΔК = Кf - Кo (strange...)
    sub' k0final k0 deltaK
    -- inlined end to op 21
    -- Exit from program to MP-3
    cccc (Procedure "MP-3" (op 3))


{-
  Block for Assigning True Addresses

  The block III-PP-3 substitutes their true addresses for the codes of quantities and the relative address of variable instructions in the instructions of the assembled programme. Determination of the types of quantities according to the values of their codes is cvarried out in accordance with Table 17 (S 19).

  The first part of the block (operators 1 -18) carries out assignment of true addresses. The direct substitution of codes of quantities or relative addresses by true address of quantities or instructions is carried out by a sub-routeine (operators 26 -42).

  This one is quite different from the machine code. unclear why.
-}

pp3_3 = do
  extern "programme header table"
  extern "final-header" -- ɣ_0* at +2, O_0* at +3
  let gamma0final = var "final-header" `offAddr` 2
      o0final = var "final-header" `offAddr` 3
  -- extern "programme"


  relocRes <- local "relocRes" Cell -- 03F2
  deltaK <- global "deltaK" Cell  -- 03F8
  deltaGamma <- global "deltaGamma" Cell  

  gammaFinal <- local "gammaFinal" (Raw 0x01FF) -- probs should be 0x200
  let vf = header `offAddr` 1 -- 0008
  let cf = header `offAddr` 3 -- 000a
  let k0 = header `offAddr` 4

  relocationTemplate <- local "relocationTemplate" (Template (TN zero relocRes UnNormalized))

  local "0x11EF" (Raw $ unsafeFromBesmAddress "11EF")
  local "0x11FF" (Raw $ unsafeFromBesmAddress "11FF")
  local "0200"   (Raw $ unsafeFromBesmAddress "0200")
  local "1200"   (Raw $ unsafeFromBesmAddress "1200")
  local "0x1B"   (Raw 0x1B)
  local "0x12"   (Raw 0x12)
  local "0xF"    (Raw 0xF)
  local "0x3ff"  (Raw 0x3ff)
  local "all-but-third" (Raw $ 0b11_1111 `B.shift` 33 B..|. 0b1_11_1111_1111 `B.shift` 22 B..|. 0b1_11_1111_1111 `B.shift` 11)

  local ",P template" (Template $ TN zero zero UnNormalized)

  local "22" (Raw 22)
  local "23" (Raw 23)

  local "A" Cell
  local "B" Cell

  cellZ <- local "cellZ" Cell
  cellX <- local "cellX" Cell
  cellC <- local "cellC" Cell

  counterK <- local "counterK" Cell
  k' <- local "k'" Cell

  deltaR <- global "deltaR" Cell
  deltaC <- global "deltaC" Cell

  toProg <- local "trans_template" (Template $ TN (var "B") (Absolute 1) UnNormalized)
  fromProg <- local "sel_template" (Template $ TN (Absolute 1) (var "A") UnNormalized)

  rawExp <- local "rawExp" Cell

  {-
  Op. 1 sets K_0 in counter K, in which will be stored the addres of the current instruction selected from the programme during functioning of the block.
  -}
  operator 1 $ do
    tN' k0 counterK
    shift' k0 (left 22) cellA
    ai fromProg cellA (op 2)
    ai toProg k0 (op 17)
    empty
    chain (op 2)

  {-
  Op. 2 transfers the next instruction from the block K to the standard cell A. and adds 1 to counter K.
  -}
  operator 2 $ do
    empty
    ai' counterK one counterK
    chain (op 3)

  {-
  Op. 3 transfers the operation code of the selected instruction to the standard cell B in which will be obtained the instruction with true address.
  note: the original code also uses a +Exp to store the actual opcode bytes along with a ^ ,STOP 13FF to select the opcode and first addr bytes
  this is all a bit confusing given how cellB is referred to in the book
  -}
  operator 3 $ do
    tExp' cellA rawExp
    addE' zero cellA cellB
    chain (op 4)

  {-
  Op. 4 transfers control to op. 11 if an instruction Ma or Mb was selected, since in them true addresses are assigned only to the third address.
  (op 51)???
  -}
  operator 4 $ mdo
    -- Ma = 22, Mb = 23
    comp rawExp (var "22") (op 5) next
    next <- comp (var "23") rawExp (op 5) mamb
    mamb <- block $ do
      bitAnd cellA (var "all-but-third") cellB
      chain (op 11)
    pure ()

  {-
  Op. 5 extracts the first address of the instruction and shifts it to the third address of the standard cell C which is reserved for the current code y, changed by the programme to the true address Y. 

  Machine code op 58
  -}
  operator 5 $ do
    bitAnd cellA firstAddr cellC
    shift'  cellC (right 22) cellC
    empty
    chain (op 6)

  {-
  Op. 6 obtains the true address in cell C
  -}
  operator 6 $ do
    clcc (op 26)
    chain (op 7)

  {-
  Op. 7 sets it in the first address of cell B.
  -}
  operator 7 $ do
    shift' cellC (left 22) cellC
    empty
    ai cellB cellC cellB
    chain (op 8)

  {-
  Op. 8 extracts the second address of the instruction and shifts it to the third address C.
  -}
  operator 8 $ do
    bitAnd cellA secondAddr cellC
    shift cellC (right 11) cellC
    chain (op 9)

  {-
  Op. 9 obtains the true address in cell C.
  -}
  operator 9 $ do
    clcc (op 26)
    chain (op 10)
    

  {-
  Op. 10 sets it in the second address of cell B.
  -}
  operator 10 $ do
    shift cellC (left 11) cellC
    ai cellB cellC cellB
    chain (op 11)

  {-
  Op. 11 extracts the third address of the instruction and sends it to cell C.
  -}
  operator 11 $ do
    bitAnd cellA thirdAddr cellC
    chain (op 12)

  {-
  Op. 12 obtains the true address in cell C.
  -}
  operator 12 $ do
    clcc (op 26)
    chain (op 13)

  {-
  Op. 13 sets it in the third address of cell B.
  -}
  operator 13 $ do
    ai cellB cellC cellB
    chain (op 14)

  {-
  In the description of BESM it was indicated that usually in the instruction "CCCC with second address", in reference to a sub-routine, the addresss of the second instruction of RTC is given in the second address. In coding the instruction "CCCC with second addresss" the addresss in RTC is an operator number assigned to the instructions of RTC. In assigning true addresses this operator number will be substituted by the true addrses of the first instruction of RTC since to obtain the correct second address of CCCC it is necessary to increas it by 1'

  Op. 14, in accordance with the above, transers control to op. 15 if an instruction CCCC has been selected in the cell.
  -}
  operator 14 $ do
    compWord rawExp (var "0x1B") (op 17) (op 15)

  {-
  op. 15 determines the case of instruction CCCC in the second address of which is a relative address, transferring control to op. 16.

  Machine code op 21
  -}
  operator 15 $ do
    bitAnd cellA secondAddr cellC
    compWord cellC zero (op 16) (op 17)

  {-
  Op. 16 increases the second address of the instruction CCCC in the cell B by 1.

  op 26 in machien code
  -}
  operator 16 $ do
    ai cellB oneSndAddr cellB
    chain (op 17)

  {-
  Op. 17 transfers the instruction from cell B back to the block.
  -}
  operator 17 $ do
    empty 
    chain (op 18)

  {-
  Op. 18, comparing the contents of counter K_f, transfers control to op. 2 if true addresses have not been assigned to all instructions of the block K.
    op 32.
  -}
  operator 18 $ do
    ai' (op 2) oneFirstAddr (op 2)
    ai (op 17) one (op 17)
    comp counterK counterKlast (op 2) (op 19)


  {-
  The second part of the block (operators 19- 25) places the initial values of variable instructions taken from block K in the cells of block ɣ reserved for them.

  Op. 19 places K_0 in counter K.
  -}
  operator 19 $ do
    tN' k0 counterK
    shift' k0 (left 22) cellA
    ai fromProg cellA (op 20) -- selection `TN K_0+1 -> A`
    chain (op 20)

  {-
  Op. 20 selects the next instruction from the block K.
  -}
  operator 20 $ do
    empty
    chain (op 21)

  {-
  Op. 21 transfers control to op., 22 if an instruction AI has been selected.
  -}
  operator 21 $ do
    tExp' cellA rawExp -- operation code
    compWord rawExp (var "0x12") (op 24) (op 22)

  {-
  Op. 22 transfers control to op. 23 if in the first address of the selected instructions AI is an addresss included in the limits between ɣ_1* and ɣ_f*. This signifies that an instruction dispatching the inital value of variable instruction has been selected, having the form
    ┌────┬─────┬─────┬──────┐
    │ AI │ "x" │     │ "y"  │
    └────┴─────┴─────┴──────┘
  where x is the true address of the initial value of the variable instruction, stored in the block ɣ, y is the true address of the variable instruction.
  -}
  -- ɣ_1* = ɣ_0* + 1 and ɣ_f* = O_0*
  operator 22 $ mdo
    bitAnd cellA firstAddr cellX
    shift cellX (right 22) cellX
    comp gamma0final cellX next (op 24) -- x <= ɣ_0*: not in block ɣ
    next <- comp o0final cellX (op 24) (op 23) -- x > ɣ_f*: not in block ɣ
    pure ()

  {-
  Op. 23 forms and carries out the instruction
    ┌────┬──────┬─────┬──────┐
    │ ,P │ y-ΔK │     │ x-Δɣ │
    └────┴──────┴─────┴──────┘

  which transfers the initial value of the variable instruction located in the block K to storage in block ɣ.
  -}
  operator 23 $ mdo
    bitAnd cellA thirdAddr cellC -- y
    sub' cellC deltaK cellC -- y - ΔK
    shift cellC (left 22) cellC
    sub' cellX deltaGamma cellX -- x - Δɣ
    ai (var ",P template") cellC transInit
    ai transInit cellX transInit
    transInit <- empty
    chain (op 24)

  {-
  Op. 24 adds 1 to counter K.
  -}
  operator 24 $ do
    ai counterK one counterK
    ai (op 20) oneFirstAddr (op 20)

    chain (op 25)

  {-
  Op. 25, comparing the contents of counter K with K_f, transfers control to op. 20 if all instructions of the programme have not been examined.
  -}
  operator 25 $ mdo
    comp counterK counterKlast (op 20) ret
    ret <- cccc (Procedure "MP-3" (op 4))  
    pure ()
  {-
  
  Operators 26 -  42 constituted a sub-routine which, for the code y located in the third address of cell C, calculates the true address Y of the corresponding quantity or instruction obtained in the third address of the same cell C.

  Operators 26- 32 test the magnitude of the code y.

  Corresponds to 39-54 in machine code

  todo: check that all the bounds aren't off by one!!!! (I think all the conditions need to be flipped actually)
  -}
  {-
  Op. 26 calls up exit from the sub-routine if 0000 <= y <= 000F (y is the address of a standard cell).
  -}
  operator 26 $ mdo
    -- if y <= 0xF { exit } else { op 27 }
    -- compiled as if 0xF < y { op 27 } else { exit }
    comp (var "0xF") cellC (op 27) exit
    exit <- jcc
    pure ()
  {-
  Op. 27 refers to op. 33 if 0010 <= y <= V_f (y is the code of the quantity having a variable address).
  -}
  operator 27 $ do
    -- might need to flip this comparison around since comp is <
    -- V_f is 0008
    -- if 0x1 <= y <= V_f { op 33 } else { op 28 }
    comp vf cellC  (op 28) (op 33)

  {-
  Op. 28 refers to op. 37 if P_1 <= y <= C_f (y is the code of a parameter or quantity from block C).
  -}
  operator 28 $ do
    -- if P_1 <= y <= C_f { op 37 } else { op 29 }
    -- todo: do I need to check for P_1 or is is it contiguous with V_f?
    comp cf cellC (op 29) (op 37)

  {-
  Op. 29 refers to op. 38 if 01A0 <= y <= 01FF (y is the code of a quantity from block gamma).
  -}
  operator 29 $ do
    -- TODO: this is what is failing
    -- todo: check this....
    -- if 0x1A0 <= y < 0x1FF { op 38 } else {op 30 }
    comp gammaFinal cellC (op 30) (op 38)

  {-
  Op. 30 refers to op. 40 if 0200 <= y <= 03FF (y is the code of a postiive relative address).

  todo: it seems to go wrong here....
  -}
  operator 30 $ do
    -- if 0x200 <= y < 0x3FF { op 40 } else {op 31 }
    comp (var "0x3ff") cellC (op 31) (op 40)

  {-
  Op. 31 calls up exit from the sub-routine if 1000 <= y <= 11EF (y is the address of a cell in DS).
  -}
  operator 31 $ mdo
    comp (var "0x11EF") cellC (op 32) exit
    exit <- jcc
    pure ()

  {-
  Op. 32 refers to op. 39 if 11F0 <= y <= 11FF (y is the code of a working cell), and top op. 41 if 1200 <= y <= 13F5 (y is the code a negative relative address).
  -}
  operator 32 $ do
    -- todo: do I actually need to do the last test?
    comp (var "0x11FF") cellC (op 41) (op 39)

  {-
  Operators 33- 36 obtain the initial value of the variable address Y according to the formula:

    Y = M_1 - 1/2 (sign delta - 1) ( m - 1) + delta

  where m_1 is the address of the first cell of the storage block to which the given variable adddress refers, m is the number of cells in the block, delta is the shift of the variable adddress.

  Op. 33 selects the information on the given address according to the magnitude of the code y, obtaining from m_1, m, and delta.
  -}
  operator 33 $ mdo
    -- [ - | 1000 | - | 00FF ]
    const_02FF <- local "const_02FF"  (Raw 0b000_000_1_00_0000_0000_0_00_0000_0000_0_00_1111_1111)
    shift cellC (left 22) cellX
    ai relocationTemplate cellX next
    next <- empty

    -- m & sign(\delta)?
    bitAnd relocRes const_02FF cellX
    -- Array start 
    bitAnd relocRes secondAddr cellZ
    shift cellZ (right 11) cellZ

    chain (op 34)

  {-
  Op. 34 determines the case of a negative shift, transferring control to
  -}
  operator 34 $ do
    comp zero relocRes (op 36) (op 35)

  {-
  Op. 35 which forms the quantity m_l + (m - 1) = m_f.
  is this math correct
  -}
  operator 35 $ do
    bitAnd relocRes firstAddr cellC
    shift cellC (right 22) cellC
    add' cellC one cellC
    sub'  cellZ cellC cellZ
    chain (op 36)

  {-
  Op. 36 obtains the initial value of the variable address Y = m_sigma + delta, where m_sigma is equal to m_1 or m_f.
  -}
  operator 36 $ do
    add' cellZ cellX cellC
    jcc

  {-
  Op. 37 obtains the true address of the parameter counter for the quantity from block C according to the formula Y = y + Delta C.
  todo: is cellC + deltaC safe? 
   -}
  operator 37 $ do
    add' cellC deltaC cellC
    jcc

  {-
  Op. 38 obtains the true address of the quantity from block gamma according to the formula Y = y + Delta gamma.
  -}
  operator 38 $ do
    add' cellC deltaGamma cellC
    jcc

  {-
  Op. 39 obtains the true address of the working cell according to the formula Y = y + Delta R.
  -}
  operator 39 $ do
    add' cellC deltaR cellC
    jcc

  {-
  Op. 40 obtains the address k' of the instructions in the block K according to the formula k' = y - 0200 + (c.K).
  -}
  operator 40 $ do
    sub' cellC (var "0200") cellC
    ai cellC counterK k'
    chain (op 42)

  {-
  Op. 41 obtains the address of instruction k' in the block K according to the formula k' = (c.K) - ( y - 1200).
  -}
  operator 41 $ do
    sub' cellC (var "1200") cellC
    sub' counterK cellC k'
    clcc (op 42)
    -- chain (op 42)

  {-
  Op. 42 obtains the true address of the isntruction according to the formula Y = k' + Delta K.
  -}
  operator 42 $ do
    add' k' deltaK cellC
    jcc


{-
  The block IV-PP-3 prints the information on the storage distribution, prints if necessary, the assembled programme and constants, transforms the constants, if necessary t the binary systema nd writes the assembled programme and cvonstants on MD-1.

  Information on storage distribution gives data on the distribution in IS of all seven blocks (S 33): block P, block C, block K, block gamma, block O, block M and block R. The printed inforamtion on each of these blocks M (i 1..7) has the form of an instructon with zero operation code, in the addresses of which are the following quantities:

    ┌────┬────────┬────────┬────────┐
    │    │ M_1^i* │ Mbar^i │ M_f^i* │
    └────┴────────┴────────┴────────┘

  ie the address of the first cell of the block, the extetd of the block and the address of the last cell of the block. In addition, a conditional number is printed for each block, an index according to which information on the given block is conveniently located on the printed tape.
  For the i-th block thsi number is printed in the form

      + iiiiiiii,i+

  Information on the storage distribution processed by block II-PP-3 , is distributed in the storage cells in successsion (one number in each cell), in the following order: Pbar, Cbar, Kbar, gamma bar, obar, Mbar, Rbar.

  Pbar_0*=0, C_0*,K_0*,gmma_0*,O_0*,M_0*,R_0*,R_f* permitting the unambiguous formation of lines of infroamtion on all blocks.

  The indices determining if it is necessary to print the programme and constants, and if it is necessary to transform constants to the binary system are given by the contents of cell DS 1100, led out to the control console of BESM.
  Unity in the third place deontoes that the programme need not be printed, unity in the second place denotes that the constants need not be printed , unity in the first place denotes that the constants need not be transformed to the binary system.
  Zeros in the corresponding places denote the contrary.

  After printing the programme and constants (if they were required to be printed), two check sums are printed (the contents of the programme with all constants relating to it are summed before and after writing on MD-1). Agreement of the check sums ensures correct recording of the constructed programme on MD-1.
-}

pp3_4 = do
  extern "programme header table"
  extern "programme"


  let binaryConvertSub_1120 = Absolute $ unsafeFromBesmAddress "1120"
  let decimalConvertSub_10a2 = Absolute $ unsafeFromBesmAddress "10A2"

  const_035d <- local "const_035d" (Raw 0x0211111111) -- 2^1,11111111
  const_035e <- local "const_035e" (Raw 0x1088888888) -- 2^8,88888888

  checksum <- local "checksum" Cell
  -- TODO: 03f1 / 03f2 are the I/O cells of DS 10A2 (and 1120) in the undated draft listing (9_391).
  -- The published book's convention (PP1) is argument in 0001, result in 0002. DS routines are ROM
  -- and can't be repointed, so these relocatable locals will never line up with a real 10A2.
  -- Switch the calls in ops 22 / 30 to pass via 0001 and read 0002 once the DS routine exists.
  cell_03f1 <- local "cell_03f1" Cell
  cell_03f2 <- local "cell_03f2" Cell
  let cell_0001 = Absolute 0x001
  -- DS 10BB holds ,TN 0001 _ 0001: copies from the address in A1 into cell_0001
  let tnInto0001 = oneFirstAndThird

  let addr_0344 = var "addr_0344"

  let controlFlags = Absolute $ unsafeFromBesmAddress "1100"

  transferCounter <- local "transferCounter" Cell

  cell_0004 <- local "cell_0004" Cell
  cell_0002 <- local "cell_0002" Cell

  -- PP2 writes γ_f here
  -- todo: avoid relying on un-allocated memory
  let cell_0006 = header `offAddr` (-1)

  const_0305 <- local "const_0305" (Raw 0x3)
  k0A1 <- extern "K0 in A1"

  local "0304" (Raw 4)

  let c1 = header `offAddr` 2 -- 0009
  let cf = header `offAddr` 3 -- C_f
  let k0 = header `offAddr` 4
  let kf = header `offAddr` 5 -- 000c
  let gamma0 = header `offAddr` 6

  extern "final-header" -- starts at 03EA

  -- todo: where is this written
  p0 <- local "P0" Cell          -- 0x3E8
  -- P₀*, the cell before block P
  const_000F <- local "const_000F" (Raw 0xF)
  pBar <- extern "Pbar"  -- 03E1
  cBar <- extern "Cbar"  -- 03E2
  let c0final = var "final-header"             -- 03E9
  let k0final = var "final-header" `offAddr` 1 -- 03EA (also T0)
  let gamma0final = var "final-header" `offAddr` 2 -- 03EB (also F0)
  let o0final = var "final-header" `offAddr` 3 -- 03EC (also M0)
  let m0final = var "final-header" `offAddr` 4 -- 03ED
  let r0final = var "final-header" `offAddr` 5 -- 03EE
  let rffinal = var "final-header" `offAddr` 6 -- 03EF

  {-
  Op. 1 carries out the prepatory instructions.
  -}
  operator 1 $ do
    tN' const_000F p0
    -- init to 1 (first block)
    tN' const_035d cell_0004
    chain (op 2)


  {-
  Op. 2 prints a number, the index of the i-th block and forms a line of information on this block.
  -}
  operator 2 $ do
    pN' cell_0004
    ai p0 one cell_0001
    shift cell_0001 (left 22) cell_0001
    shift pBar (left 11) cell_0002
    ai cell_0001 cell_0002 cell_0001
    ai cell_0001 c0final cell_0001
    chain (op 3)

  {-
  Op. 3 prints the line of information.
  -}
  operator 3 $ do
    callRtc printSubroutine_03a4 printEntry_039c
    chain (op 4)


  {-
  Op. 4 realizes address-modification in op. 2
  -}
  operator 4 $ do
    ai (op 2 `offAddr` 1) oneFirstAddr (op 2 `offAddr` 1)
    ai (op 2 `offAddr` 3) oneFirstAddr (op 2 `offAddr` 3)
    ai (op 2 `offAddr` 5) oneSndAddr   (op 2 `offAddr` 5)
    add' cell_0004 const_035d cell_0004
    chain (op 5)

  {-
  Op. 5 repeats the functioning of operators 2-4 seven times.
  -}
  operator 5 $ do
    comp cell_0004 const_035d (op 2) (op 6)

  {-
  Op. 6 carries out the prepatory instructions connected with summing and prining the instructions.
  -}
  operator 6 $ do
    pN' const_035e
    pN' const_035d
    bitAnd controlFlags (var "0304") cell_0004
    ai tnInto0001 k0A1 (op 7)
    tN' k0 transferCounter
    chain (op 7)

  {-
  Op. 7 selects the next instruction from block K and adds it to the check sum.
  -}
  operator 7 $ do
    empty  -- Transfer from K 
    ai' checksum cell_0001 checksum
    ai transferCounter one transferCounter
    chain (op 8)


  {-
  Op.  8 verifies if it is necessary to print the instruction (YES  -- op. 9, NO -- op. 10).
  -}
  operator 8 $ do
    comp const_0305 controlFlags (op 10) (op 9)

  {-
  Op. 9 prints the instruction.
  -}
  operator 9 $ do
    callRtc printSubroutine_03a4 printEntry_039c
    chain (op 10)

  {-
  Op. 10 carries out address-modification of selection instructions in op. 7.
  -}
  operator 10 $ do
    ai (op 7) oneFirstAddr (op 7)
    chain (op 11)

  {-
  Op. 11 repeats operators 7-10 for all instructions of the programme.
  -}
  operator 11 $ do
    comp transferCounter kf (op 7) (op 12)

  {-
  Op. 12 carries out prepatory instructions connected with summation and printing the constnats from block gamma.
  -}
  operator 12 $ do
    shift gamma0 (left 22) cell_0001
    ai tnInto0001 cell_0001 (op 13)
    tN' gamma0 transferCounter
    chain (op 13)

  {-
  Op. 13 selects from block gamma the next constant and adds it to the check sum.
  -}
  operator 13 $ do
    empty  -- Transfer from gamma 
    ai transferCounter one transferCounter
    ai' checksum cell_0001 checksum
    chain (op 14)

  {-
  Op. 14 verifies if it is necessar yto print the constants from the block (YEs -- op. 15, No -- op. 16).
  -}
  operator 14 $ do
    comp const_0305 controlFlags (op 16) (op 15)

  {-
  Op. 15 prints the constants from block gamma.
  -}
  operator 15 $ do
    callRtc printSubroutine_03a4 printEntry_039c
    chain (op 16)

  {-
  Op. 16 carries out modification of the selection instruction addresses in op. 13.
  -}
  operator 16 $ do
    ai (op 13) oneFirstAddr (op 13)
    chain (op 17)

  {-
  Op. 17 repeats the function of operators 13-16 for all constants of block gamma.
  -}
  operator 17 $ do
    comp transferCounter cell_0006 (op 13) (op 18)

  {-
  Op. 18 writes blocks K and gamma on MD-1 in cells K_1* -K_f* and gamma_1* - gamma_f * respectively and reads block C from MD-2 into IS.
  -}
  operator 18 $ mdo
    -- Write K to MD-1
    ai k0 one cell_0001
    ai k0final one cell_0002
    shift cell_0002 (left 11) cell_0002
    ai cell_0001 cell_0002 cell_0001
    ai maAddr cell_0001 maAddr
    shift gamma0final (left 11) cell_0001 -- sus: this should be K_f*?
    ai mbAddr cell_0001 mbAddr
    -- todo investigate this absolute
    maAddr <- ma (Absolute 0x0301) zero zero
    mbAddr <- mb zero

    -- Write gamma to MD-1
    ai gamma0 one cell_0001
    ai gamma0final one cell_0002 -- sus feels like this should be gamma0 final??
    shift cell_0002 (left 11) cell_0002
    ai cell_0001 cell_0002 cell_0001
    ai ma2 cell_0001 ma2
    shift o0final (left 11) cell_0001
    ai mb2 cell_0001 mb2
    -- Ma 0x030N n1 a | Mb n2 copies a.. into n1..=n2 on MD-N
    ma2 <- ma (Absolute 0x0301) zero zero
    mb2 <- mb zero

    -- Read C from MD-2 ~addr 970
    shift c1 (left 11) cell_0001
    ai ma3 cell_0001 ma3
    shift cf (left 11) cell_0001
    ai mb3 cell_0001 mb3
    -- todo: audit the 0x0102
    ma3 <- ma (Absolute 0x0102) zero (var "programme")
    mb3 <- mb zero
 
    -- Prepare for constant processing
    bitAnd controlFlags (var "const_0305") cell_0004
    tN' zero transferCounter
    ai const_035e const_035d cell_0001
    pN' cell_0001
    chain (op 19)

  {-
  Op. 19 transfers the constant from block C to the standard cell.
  -}
  operator 19 $ do
    tN' (var "programme") cell_03f1
    tN' cell_03f1 cell_03f2 -- todo: this should technically be handled by the conversion routines?
    ai' checksum cell_03f1 checksum -- note: code uses same cell as P0 for checksum
    chain (op 20)


  -- comp cell_0004 const_01b9 const_034b (op 22)

  --  comp one cell_0004 const_034c (op 21)
  {-
  flags are stored in 0x1100 ... (dont print prog) (dont print consts) (dont encode binary)
  Op. 20 verifies if it is necessary to tansform the constant to the binary system (YES -- op. 21, No -- op. 22).
  -}
  operator 20 $ do
    comp cell_0004 one (op 21) (op 22)

  {-

  Op. 21 transforms the constant to the binary system..
  -}
  operator 21 $ do
    clcc binaryConvertSub_1120
    chain (op 23)

  {-
  Op. 22 transforms a binary constant to the decimal system, preparing it at the same time for printing.
  -}
  operator 22 $ do
    clcc decimalConvertSub_10a2
    tN' cell_03f2 cell_03f1
    chain (op 23)
  {-
  Op. 23 verifies it if is necessary to print the constant (YES -- op. 24, NO -- op. 25).
  -}
  operator 23 $ do
    comp one cell_0004 (op 25) (op 24)
    -- compMod cell_03f1 one (op 24) (op 25)

  {-
  Op. 24 prints the constant in the decimal system.
  -}
  operator 24 $ do
    pN' cell_03f1
    chain (op 25)

  {-
  Op. 25 adds the binary constant to the check sum and sends it to block C.
  -}
  operator 25 $ do
    add' checksum cell_03f1 checksum -- this appears to be redundant: should have been done by op 19
    tN' cell_03f2 (var "programme") -- this overwrites everything with 0, why
    chain (op 26)
    

  {-
  Op. 26 carries out modification of addresses in op. 25 -and op .19 .
  -}
  operator 26 $ do

    ai (op 19) oneFirstAddr (op 19)
    ai transferCounter one transferCounter
    ai (op 25 `offAddr` 1) one (op 25 `offAddr` 1)
    chain (op 27)

  {-
  Op. 27 repeats functioning of operators 19-26 for all constants of the block C.
  -}
  operator 27 $ do -- this seems totally wrong?
    comp transferCounter cBar (op 19) (op 28)

  {-
  Op. 28 writes block C on Md-1 in cells C_1* - C_f* and prints the first check sum.
  -}
  operator 28 $ mdo
    add' c0final one cell_0001
    shift cell_0001 (left 11) cell_0001
    -- Write C to MD-1 (addresses uncertain)
    ai maAddr cell_0001 maAddr
    shift k0final (left 11) cell_0001
    ai mbAddr cell_0001 mbAddr 

    -- Ma 0x030N n1 a | Mb n2 copies a.. into n1..=n2 on MD-N
    maAddr <- ma (Absolute 0x0301) zero (var "programme")
    mbAddr <- mb zero 
    tN' checksum cell_03f1 
    clcc decimalConvertSub_10a2
    pN' cell_03f2

    chain (op 29)

  {-
  Op. 29 reads the contents of the programme with all of its constant from MD-1.
  -}
  operator 29 $ do
    -- initialize transfer counter
    -- read (using ma and mb) into standard location
    -- initialize checksum
    chain (op 30)

  {-
  Op. 30 and op. 31 repeat summation of the programme and its constants.
  -}
  operator 30 $ do
    -- add next constant / instr 
    chain (op 31)

  {-
  Op. 31 repeats summation of the programme and its constants.
  -}
  operator 31 $ do
    -- until transfer count < max continue
    comp zero zero (op 30) (op 32)

  {-
  Op. 32 prints the second check sum.
  -}
  operator 32 $ do
    -- Print final checksum
    tN' checksum cell_03f1
    clcc decimalConvertSub_10a2
    pN' cell_03f2
    stop
