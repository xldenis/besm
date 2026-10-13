{-# LANGUAGE DataKinds #-}
-- Dump the assembled layout of PP-BESM's compiler (compile-pp) for coverage attribution.
-- Run from a compile-pp checkout:  stack runghc -- -iapp <this file>
-- Output lines (per pass module):
--   M <pass>
--   P <procIx> <name> <memStart> <len>
--   K <addr> <size> <name>                     local constant (data)
--   B <addr> <opnum> <len> <term> <kinds>      block in layout order; kinds = comma list of cell kinds
--   E <opnum> <len>                            block in emission (source) order
module Main where

import Besm.Assembler
import Besm.Assembler.Syntax
import Compiler (compiledModules, pp1Procedures, pp2Procedures, pp3Procedures)
import qualified Data.Map as M
import Control.Monad
import Data.List (intercalate)

kindI :: Show a => Instr a -> String
kindI i = head (words (show i))

kindT :: Show a => Term a -> [String]
kindT t = case t of
  RetRTC _ -> ["RetRTC", "RetCell"]
  Chain _ -> []
  _ -> [head (words (show t))]

dumpMod :: Int -> [Procedure Address] -> ModuleAssembly 'Absolutized -> IO ()
dumpMod pass inputs m = do
  putStrLn $ "M " ++ show pass
  forM_ (zip3 [0 :: Int ..] inputs (procs m)) $ \(ix, inp, p) -> do
    let nm = procName p
        Just start = ProcStart nm `M.lookup` offsetMap m
    putStrLn $ unwords ["P", show ix, nm, show start, show (procedureLen p)]
    let go off (Def _ cn c) = do
          putStrLn $ unwords ["K", show off, show (constantSize c), show cn]
          return (off + constantSize c)
        go off _ = return off
    _ <- foldM go start (constDefs p)
    forM_ (blocks p) $ \b -> do
      let ks = map kindI (instrs b) ++ kindT (terminator b)
      putStrLn $ unwords ["B", show (baseAddress b), show (operatorNum b), show (blockLen b), head (kindT (terminator b) ++ ["Chain"]), intercalate "," ks]
    forM_ (blocks inp) $ \b ->
      putStrLn $ unwords ["E", show (operatorNum b), show (blockLen b)]

main :: IO ()
main = case compiledModules of
  Left err -> mapM_ putStrLn err
  Right (pp1, pp2, pp3) -> do
    dumpMod 1 pp1Procedures pp1
    dumpMod 2 pp2Procedures pp2
    dumpMod 3 pp3Procedures pp3
