module SSA.PrettyPrint (prettyPrint) where

import Data.List (intercalate)
import qualified Data.Map as Map
import qualified Data.Set as Set
import SSA

prettyPrint :: Program -> String
prettyPrint program = unlines $ intercalate [""] $
  [block "entry" $
    [ "locals: " ++ regs (Set.toAscList $ programLocals program)
    , "result: " ++ reg (programResult program)
    ] ++ block "body" (code $ programCode program)] ++
  map function (Map.toAscList $ programFuns program) ++
  [block "quotes" [quotedId qid ++ " = " ++ quoted value
    | (qid, value) <- Map.toAscList $ programQuoted program]
    | not $ Map.null $ programQuoted program]
  where
    reg rid@(RegID n) = '%' : show n ++
      maybe "" (\name -> "(" ++ name ++ ")")
        (Map.lookup rid $ programRegNames program)
    regs values = "[" ++ intercalate ", " (map reg values) ++ "]"

    function (fid, fun) = block
      ("function " ++ functionId fid ++
        maybe "" (\name -> "(" ++ name ++ ")") (funName fun)) $
      [ "args: " ++ regs (funArgs fun)
      , "closure: " ++ reg (funClosureRcv fun)
      , "locals: " ++ regs (Set.toAscList $ funLocals fun)
      ] ++
      (if Map.null (funCaptures fun) then ["captures: []"]
       else block "captures" [reg source ++ " -> " ++ reg local
         | (source, local) <- Map.toAscList $ funCaptures fun]) ++
      block "body" (code $ funCode fun)

    code = concatMap instruction
    instruction instr = case instr of
      Neg dst src -> operation dst "Neg" [src]
      Add dst l r -> operation dst "Add" [l, r]
      Sub dst l r -> operation dst "Sub" [l, r]
      Mul dst l r -> operation dst "Mul" [l, r]
      Div dst l r -> operation dst "Div" [l, r]
      Rem dst l r -> operation dst "Rem" [l, r]
      BitAnd dst l r -> operation dst "BitAnd" [l, r]
      BitOr dst l r -> operation dst "BitOr" [l, r]
      BitNot dst src -> operation dst "BitNot" [src]
      Shl dst l r -> operation dst "Shl" [l, r]
      Shr dst l r -> operation dst "Shr" [l, r]
      Copy dst src -> operation dst "Copy" [src]
      Ld dst src -> operation dst "Ld" [src]
      LdInt dst value -> assign dst $ "LdInt " ++ show value
      LdQuoted dst qid -> assign dst $ "LdQuoted " ++ quotedId qid
      Store ptr src -> ["Store " ++ reg ptr ++ ", " ++ reg src]
      AllocVar dst src -> operation dst "AllocVar" [src]
      Ret src -> ["Ret " ++ reg src]
      CallClosure dst target args ->
        assign dst $ "CallClosure " ++ reg target ++ " " ++ regs args
      MkClosure dst fid -> assign dst $ "MkClosure " ++ functionId fid
      If cond yes no (Phi dst (y, n)) ->
        ["If {"] ++ indent (condition cond) ++
        ["} then {"] ++ indent (code yes) ++
        ["} else {"] ++ indent (code no) ++ ["}"] ++
        assign dst ("Phi [then: " ++ reg y ++ ", else: " ++ reg n ++ "]")

    assign dst value = [reg dst ++ " = " ++ value]
    operation dst op args = assign dst $ op ++ " " ++ intercalate ", " (map reg args)

    condition cond = case cond of
      And l r -> block "And" $ condition l ++ condition r
      Or l r -> block "Or" $ condition l ++ condition r
      Not value -> block "Not" $ condition value
      Eq instructions l r -> comparison "Eq" instructions l r
      Neq instructions l r -> comparison "Neq" instructions l r
      Gt instructions l r -> comparison "Gt" instructions l r
      Le instructions l r -> comparison "Le" instructions l r

    comparison op instructions l r =
      let test = [op ++ " " ++ reg l ++ ", " ++ reg r]
      in if null instructions then test else block "block" (code instructions ++ test)

indent :: [String] -> [String]
indent = map ('\t':)

block :: String -> [String] -> [String]
block label body = [label ++ " {"] ++ indent body ++ ["}"]

functionId :: FID -> String
functionId (FunID n) = '@' : show n

quotedId :: QID -> String
quotedId (QuotedID n) = '#' : show n

quoted :: Quoted -> String
quoted (QSym name) = "symbol " ++ show name
quoted (QCons car cdr) = "(" ++ arg car ++ " . " ++ arg cdr ++ ")"
  where
    arg (QInt n) = show n
    arg (QRef value) = quoted value
