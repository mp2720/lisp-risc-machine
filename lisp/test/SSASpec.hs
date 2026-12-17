module SSASpec (spec) where

import qualified AST as A
import Control.Monad (forM_)
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR)
import qualified Data.Map as Map
import Data.Map (Map)
import qualified Data.Set as Set
import Diagnostics (Diagn(..), P(Pos))
import qualified SSA as I
import SSA
import Test.Hspec

-- A small independent interpreter for the emitted subset. It deliberately
-- rejects reads before definition, register reassignment and unsupported ops.
-- Calls execute through CallClosure, including receiving closures and captures.
data Value
  = Number Int
  | Cell Int
  | Quoted I.QID
  | Closure I.FID (Map I.RID Value)
  deriving Eq

instance Show Value where
  show (Number n) = show n
  show (Cell n) = "cell#" ++ show n
  show (Quoted (I.QuotedID n)) = "quote#" ++ show n
  show (Closure (I.FunID n) _) = "closure#" ++ show n

data Machine = Machine {
  registers :: Map I.RID Value,
  heap :: Map Int Value,
  nextCell :: Int
}

emptyMachine :: Machine
emptyMachine = Machine Map.empty Map.empty 0

reg :: Machine -> I.RID -> Value
reg m r = case Map.lookup r (registers m) of
  Just v -> v
  Nothing -> error "read of an undefined register"

putReg :: I.RID -> Value -> Machine -> Machine
putReg r v m
  | Map.member r (registers m) = error "register reassignment"
  | otherwise = m{registers = Map.insert r v (registers m)}

number :: Value -> Int
number (Number n) = n
number _ = error "expected integer"

execCode :: Program -> [I.Instr] -> Machine -> (Maybe Value, Machine)
execCode _ [] m = (Nothing, m)
execCode _ (I.Ret r:_) m = (Just $ reg m r, m)
execCode ctx (instr:rest) m = execCode ctx rest (step instr m)
  where
    step (I.Ret _) = error "return is handled by execCode"
    step (I.LdInt dst n) = putReg dst (Number n)
    step (I.LdQuoted dst qid) = putReg dst (Quoted qid)
    step (I.Copy dst src) = \s -> putReg dst (reg s src) s
    step (I.Neg dst src) = unary dst src negate
    step (I.BitNot dst src) = unary dst src complement
    step (I.Add dst l r) = binary dst l r (+)
    step (I.Sub dst l r) = binary dst l r (-)
    step (I.Mul dst l r) = binary dst l r (*)
    step (I.Div dst l r) = binary dst l r div
    step (I.Rem dst l r) = binary dst l r rem
    step (I.BitAnd dst l r) = binary dst l r (.&.)
    step (I.BitOr dst l r) = binary dst l r (.|.)
    step (I.Shl dst l r) = binary dst l r shiftL
    step (I.Shr dst l r) = binary dst l r shiftR
    step (I.AllocVar dst src) = \s ->
      let address = nextCell s
      in putReg dst (Cell address) s{
        heap = Map.insert address (reg s src) (heap s), nextCell = address + 1}
    step (I.Ld dst src) = \s -> case reg s src of
      Cell address -> putReg dst (heap s Map.! address) s
      _ -> error "load from non-cell"
    step (I.Store ptr src) = \s -> case reg s ptr of
      Cell address -> s{heap = Map.insert address (reg s src) (heap s)}
      _ -> error "store to non-cell"
    step (I.CallClosure dst target args) = \s ->
      let (value, s') = invoke ctx (reg s target) (map (reg s) args) s
      in putReg dst value s'
    step (I.MkClosure dst fid) = \s ->
      let fun = (programFuns ctx Map.! fid)
          captures = Map.fromList [(local, reg s source)
            | (source, local) <- Map.toList (funCaptures fun)]
      in putReg dst (Closure fid captures) s
    step (I.If cond yes no (I.Phi dst (y, n))) = \s ->
      let (choice, s1) = execCond ctx cond s
          (result, s2) = execCode ctx (if choice then yes else no) s1
      in case result of
        Nothing -> putReg dst (reg s2 $ if choice then y else n) s2
        Just _ -> error "return inside expression branch"
    binary dst l r f s = putReg dst (Number $ f (number $ reg s l) (number $ reg s r)) s
    unary dst src f s = putReg dst (Number $ f (number $ reg s src)) s

execCond :: Program -> I.Cond -> Machine -> (Bool, Machine)
execCond ctx cond m = case cond of
  I.And l r -> let (v, s) = execCond ctx l m in
    if v then execCond ctx r s else (False, s)
  I.Or l r -> let (v, s) = execCond ctx l m in
    if v then (True, s) else execCond ctx r s
  I.Not c -> let (v, s) = execCond ctx c m in (not v, s)
  I.Eq code l r -> comparison (==) code l r
  I.Neq code l r -> comparison (/=) code l r
  I.Gt code l r -> comparison (\a b -> number a > number b) code l r
  I.Le code l r -> comparison (\a b -> number a <= number b) code l r
  where
    comparison f code l r =
      let (_, s) = execCode ctx code m
      in (f (reg s l) (reg s r), s)

invoke :: Program -> Value -> [Value] -> Machine -> (Value, Machine)
invoke ctx closure@(Closure fid captures) args m =
  let fun = (programFuns ctx Map.! fid)
      bindings = (funClosureRcv fun, closure) : zip (funArgs fun) args
      childRegs = Map.union (Map.fromList bindings) captures
      (result, child) = execCode ctx (funCode fun) m{registers = childRegs}
  in if length args /= length (funArgs fun) then error "arity mismatch"
     else case result of
       Just v -> (v, child{registers = registers m})
       Nothing -> error "missing return"
invoke _ _ _ _ = error "expected closure"

lower :: String -> (Maybe Program, [Diagn])
lower source = case A.parse source of
  (Just body, []) -> walk body
  _ -> error "invalid test AST"

compile :: String -> (I.RID, Program, [I.Instr])
compile source = case lower source of
  (Just program, _) -> (programResult program, program, programCode program)
  _ -> error "unexpected lowering error"

run :: String -> (Value, Program, Machine)
run source =
  let (dst, program, code) = compile source
      (_, m) = execCode program code emptyMachine
  in (reg m dst, program, m)

resultOf :: String -> Value
resultOf source = let (v, _, _) = run source in v

p :: P
p = Pos 1 1

spec :: Spec
spec = do
  describe "example programs" $
    forM_ [("factorial", 720), ("closure-composition", 41),
           ("shared-counter", 12), ("short-circuit", 3), ("sequential-let", 111)] $
      \(name, expected) -> it ("runs " ++ name ++ " through parsing and lowering") $ do
        source <- readFile $ "examples/" ++ name ++ ".lisp"
        resultOf source `shouldBe` Number expected
        null (snd $ lower source) `shouldBe` True

  describe "public walk API" $ do
    it "returns a complete entry program for a literal body" $ do
      let (result, diagnostics) = walk $ A.Body [] (A.IntLit p 42)
      case result of
        Just program -> do
          let dst = programResult program
          program `shouldBe` Program {
            programLocals = Set.singleton dst,
            programCode = [I.LdInt dst 42],
            programResult = dst,
            programRegNames = Map.empty,
            programFuns = Map.empty,
            programQuoted = Map.empty
          }
        Nothing -> expectationFailure "literal lowering failed"
      null diagnostics `shouldBe` True

    it "retains warnings without suppressing a program" $ do
      let (program, diagnostics) = lower "(define x 1) (define x 2) x"
      program `shouldSatisfy` (/= Nothing)
      length [() | DWarn _ _ <- diagnostics] `shouldBe` 1
      length [() | DErr _ _ <- diagnostics] `shouldBe` 0
      resultOf "(define x 1) (define x 2) x" `shouldBe` Number 2

    it "collects errors in discovery order and suppresses invalid SSA" $ do
      let first = Pos 2 3
          second = Pos 4 5
          third = Pos 6 7
          body = A.Body [A.Expr first (A.Symbol first "a")]
            (A.Add second (A.Symbol second "b") (A.Symbol third "c"))
          (program, diagnostics) = walk body
      program `shouldBe` Nothing
      [position | DErr position _ <- diagnostics] `shouldBe` [first, second, third]

    it "keeps warnings when a later error invalidates the program" $ do
      let (program, diagnostics) = lower "(define x 1) (define x 2) missing"
      program `shouldBe` Nothing
      case diagnostics of
        [DWarn _ _, DErr _ _] -> pure ()
        _ -> expectationFailure "warnings/errors were lost or reordered"

    it "is deterministic and does not share state between walks" $ do
      let source = "(define (f x) (if x (quote a) (quote b))) (f 1)"
          (first, _) = lower source
          (second, _) = lower source
      first `shouldBe` second
      fst (lower "(define x 1) x") `shouldSatisfy` (/= Nothing)
      fst (lower "x") `shouldBe` Nothing

    it "shares one quote table between entry and nested functions" $ do
      let (_, program, _) = compile "(define (f) (quote same)) (quote same)"
          fun = onlyFunction program
      Map.size (programQuoted program) `shouldBe` 1
      case (programCode program, funCode fun) of
        ([I.MkClosure _ _, I.LdQuoted _ a], [I.LdQuoted _ b, I.Ret _]) -> a `shouldBe` b
        _ -> expectationFailure "missing quote references in returned program"

    forM_ [
        "(define (f x) (if (<= x 0) 0 (+ x (f (- x 1))))) (f 4)",
        "(define x 1) (define (make) (let ((saved x)) (lambda () (+ saved (setq x (+ x 1)))))) ((make))",
        "(if (and 1 (not (quote nil))) (begin (define x 2) x) 3)",
        "(let ((x (if (quote nil) 1 2)) (y (+ x 3))) y)",
        "(lambda (x) (lambda () (let ((alias x)) (lambda () (+ x alias)))))"
      ] $ \source ->
      it ("returns single-assignment register namespaces for " ++ source) $ do
        let (_, program, _) = compile source
            functions = Map.elems (programFuns program)
            entryDefs = codeDefinitions (programCode program)
            functionDefs fun = funClosureRcv fun :
              funArgs fun ++ Map.elems (funCaptures fun) ++ codeDefinitions (funCode fun)
            allDefs = entryDefs ++ concatMap functionDefs functions
            allLocals = Set.unions (programLocals program : map funLocals functions)
        Set.fromList entryDefs `shouldBe` programLocals program
        forM_ functions $ \fun -> Set.fromList (functionDefs fun) `shouldBe` funLocals fun
        length allDefs `shouldBe` Set.size (Set.fromList allDefs)
        Set.fromList allDefs `shouldBe` allLocals
        Set.member (programResult program) (programLocals program) `shouldBe` True

  describe "completed expression lowering" $ do
    forM_ [("(quote nil)", 2), ("(quote true)", 1), ("0", 1), ("7", 1),
           ("(quote other)", 1), ("(quote (1 . 2))", 1), ("(lambda () 0)", 1)] $ \(condition, expected) ->
      it ("uses nil-only truth for " ++ condition) $
        resultOf ("(if " ++ condition ++ " 1 2)") `shouldBe` Number expected

    forM_ [("(== 1 1)", "true"), ("(== 1 2)", "nil"),
           ("(not (quote nil))", "true"), ("(not 0)", "nil"),
           ("(and 7 9)", "true"), ("(or (quote nil) 0)", "true"),
           ("(and (quote nil) (/ 1 0))", "nil"), ("(or 1 (/ 1 0))", "true")] $ \(expr, expected) ->
      it ("materializes boolean " ++ expr) $
        symbolResult expr `shouldBe` expected

    it "uses materialized booleans as comparison operands" $
      resultOf "(if (== (== 1 1) (quote true)) 7 9)" `shouldBe` Number 7

    it "evaluates nested conditional values as conditions" $
      resultOf "(if (if (quote nil) 1 (quote nil)) 7 9)" `shouldBe` Number 9

    it "evaluates a non-structural predicate exactly once" $
      resultOf "(define x 0) (if (setq x (+ x 1)) 7 9) x" `shouldBe` Number 1

    it "keeps predicate definitions inside begin's lexical scope" $
      errorCount "(if (begin (define hidden 1) hidden) 7 9) hidden" `shouldBe` 1

    forM_ ["true", "nil"] $ \name ->
      it ("leaves bare " ++ name ++ " as an ordinary unbound name") $
        errorCount name `shouldBe` 1

    it "allows local names true/nil without changing internal boolean constants" $
      resultOf "(let ((nil 17) (true 19)) (+ nil true))" `shouldBe` Number 36

  describe "sequential immutable let and scoped begin" $ do
    it "lets each initializer read preceding bindings" $
      resultOf "(let ((x 2) (y (+ x 3)) (z (* y x))) z)" `shouldBe` Number 10

    it "evaluates a binding's initializer before shadowing its name" $
      resultOf "(let ((x 7)) (let ((x (+ x 1)) (y x)) (+ x y)))" `shouldBe` Number 16

    it "supports sequential rebinding without changing earlier values" $
      resultOf "(let ((x 3) (old (lambda () x)) (x (+ x 1))) (+ (old) x))" `shouldBe` Number 7

    it "restores outer names after let" $
      resultOf "(define x 3) (let ((x 9)) x) x" `shouldBe` Number 3

    it "does not expose later bindings to earlier initializers" $
      errorCount "(let ((x later) (later 2)) x)" `shouldBe` 1

    it "rejects mutation of a let binding" $
      errorCount "(let ((x 1)) (setq x 2))" `shouldBe` 1

    it "does not make an immutable alias to a mutable variable itself mutable" $
      errorCount "(define x 1) (let ((y x)) (setq y 2))" `shouldBe` 1

    it "captures a let snapshot independently of subsequent mutable updates" $
      resultOf "(define x 1) (let ((snapshot x)) (setq x 9) snapshot)" `shouldBe` Number 1

    it "copies a conditional result before evaluating the next initializer" $
      resultOf "(define x 0) (let ((selected (if (quote nil) (setq x 100) (setq x 3))) (snapshot x)) (+ selected snapshot))"
        `shouldBe` Number 6

    it "continues checking later initializers after an error" $
      errorCount "(let ((a missingA) (b missingB)) missingC)" `shouldBe` 3

    it "evaluates begin's body and returns its final value" $
      resultOf "(begin (define x 2) (setq x 5) (+ x 1))" `shouldBe` Number 6

    it "restores shadowed names after begin" $
      resultOf "(define x 3) (begin (define x 9) x) x" `shouldBe` Number 3

    it "does not leak begin definitions to the surrounding body" $
      errorCount "(begin (define hidden 1) hidden) hidden" `shouldBe` 1

    it "does not leak a branch's definitions into another branch" $
      errorCount "(if 1 (begin (define hidden 1) hidden) hidden)" `shouldBe` 1

    it "does not expose skipped short-circuit definitions afterward" $
      errorCount "(and (quote nil) (begin (define hidden 1) hidden)) hidden" `shouldBe` 1

    it "retains an escaping closure's begin-local cell" $
      resultOf "(define f (begin (define x 1) (lambda () (setq x (+ x 1))))) (f) (f)" `shouldBe` Number 3

    it "keeps definitions within a let body visible inside that body" $
      resultOf "(let ((x 3)) (define y 4) (+ x y))" `shouldBe` Number 7

  describe "closure applications" $ do
    it "calls a computed lambda with arguments" $
      resultOf "((lambda (x y) (+ x y)) 20 22)" `shouldBe` Number 42

    it "calls a zero-argument named function" $
      resultOf "(define (f) 42) (f)" `shouldBe` Number 42

    it "runs recursive calls through the receiving closure" $
      resultOf "(define (fact n) (if (<= n 1) 1 (* n (fact (- n 1))))) (fact 6)" `shouldBe` Number 720

    it "keeps caller values live across branching recursion" $
      resultOf "(define (fib n) (if (<= n 1) n (+ (fib (- n 1)) (fib (- n 2))))) (fib 8)" `shouldBe` Number 21

    it "calls a closure returned by another call" $
      resultOf "(define (make x) (lambda (y) (+ x y))) ((make 20) 22)" `shouldBe` Number 42

    it "passes a closure to another function" $
      resultOf "(define (apply f x) (f x)) (apply (lambda (n) (* n n)) 7)" `shouldBe` Number 49

    it "calls through a mutable closure variable" $
      resultOf "(define f (lambda (x) (+ x 1))) (f 41)" `shouldBe` Number 42

    it "captures an outer receiving closure for a later recursive call" $
      resultOf "(define (f n) (if (<= n 0) 10 ((lambda () (f (- n 1)))))) (f 4)" `shouldBe` Number 10

    it "evaluates the receiver before arguments and arguments left-to-right" $
      resultOf "(define x 0) ((begin (setq x 1) (lambda (a b) 0)) (begin (setq x (+ (* x 10) 2)) 0) (begin (setq x (+ (* x 10) 3)) 0)) x" `shouldBe` Number 123

    it "retains the receiver value when an argument replaces its mutable binding" $
      resultOf "(define f (lambda (x) 1)) (f (begin (setq f (lambda (x) 2)) 0))" `shouldBe` Number 1

    it "retains argument values read before another argument mutates their cell" $
      resultOf "(define x 1) ((lambda (a b) (+ a b)) x (setq x 2))" `shouldBe` Number 3

    it "continues checking arguments after an unresolved receiver" $
      errorCount "(missingTarget missingArg1 missingArg2)" `shouldBe` 3

    it "calls a mutable-capture closure repeatedly after its creator returns" $
      resultOf "(define (make) (define x 0) (lambda () (setq x (+ x 1)))) (define counter (make)) (counter) (counter)" `shouldBe` Number 2

    it "short-circuits calls used as conditions and as values" $
      resultOf "(define x 0) (define (tick) (setq x (+ x 1))) (and (quote nil) (tick)) (or 1 (tick)) x" `shouldBe` Number 0

  describe "capture alias invariants" $ do
    it "keeps an outer value and its copied let binding as distinct captures" $ do
      let source = "(define (outer x) (lambda () (let ((alias x)) (lambda () (+ x alias))))) (define middle (outer 21)) (define inner (middle)) (inner)"
          (value, ctx, _) = run source
      value `shouldBe` Number 42
      map (Map.size . funCaptures) (Map.elems $ programFuns ctx) `shouldMatchList` [2, 1, 0]

    it "preserves values through several copied bindings and nested captures" $
      resultOf "(define (outer x) (lambda () (let ((a x) (b a) (c b)) (lambda () (+ (+ x a) (+ b c)))))) (define middle (outer 5)) (define inner (middle)) (inner)" `shouldBe` Number 20

    it "keeps a captured immutable alias distinct from a later shadow" $
      resultOf "(define (outer x) (lambda () (let ((alias x) (x 1)) (lambda () (+ x alias))))) (define middle (outer 41)) (define inner (middle)) (inner)" `shouldBe` Number 42

    it "keeps a captured cell and a value snapshot as distinct captures" $
      resultOf "(define x 1) (define (outer) (let ((snapshot x)) (lambda () (+ x snapshot)))) (define inner (outer)) (setq x 9) (inner)" `shouldBe` Number 10

    it "preserves captured function identity through immutable aliases" $
      resultOf "(define (outer n) (lambda () (let ((alias outer)) (lambda (x) (if (<= x 0) 7 (((alias 0)) (- x 1))))))) (define middle (outer 0)) (define inner (middle)) (inner 3)" `shouldBe` Number 7

  describe "register names" $ do
    it "names original parameters, closures, cells and immutable bindings" $ do
      let (result, program, _) = compile "(define (outer x) (define cell x) (let ((saved cell)) (lambda () (+ x (+ cell saved))))) outer"
          named = [fun | fun <- Map.elems (programFuns program), funName fun == Just "outer"]
      case named of
        [fun] -> case (funArgs fun, funCode fun) of
          ([arg], [I.AllocVar cell _, I.Ld _ _, I.Copy saved _, I.MkClosure _ _, I.Ret _]) ->
            programRegNames program `shouldBe` Map.fromList
              [(result, "outer"), (funClosureRcv fun, "outer"),
               (arg, "x"), (cell, "cell"), (saved, "saved")]
          _ -> expectationFailure "unexpected outer function"
        _ -> expectationFailure "missing outer function"

    it "retains names for shadowed cells after their lexical scopes end" $ do
      let (_, program, code) = compile "(define x 1) (begin (define x 2) x) x"
          cells = [dst | I.AllocVar dst _ <- code]
      length cells `shouldBe` 2
      programRegNames program `shouldBe` Map.fromList [(cell, "x") | cell <- cells]

    it "gives each immutable binding its own register and name" $ do
      let (result, program, code) = compile "(let ((x 1) (alias x)) alias)"
      case code of
        [I.LdInt value 1, I.Copy x source, I.Copy alias previous] -> do
          (source, previous, result) `shouldBe` (value, x, alias)
          Set.size (Set.fromList [value, x, alias]) `shouldBe` 3
          programRegNames program `shouldBe` Map.fromList [(x, "x"), (alias, "alias")]
        _ -> expectationFailure "expected a fresh copy for each binding"

    it "names copies made by let while keeping captured registers unnamed" $ do
      let (_, program, _) = compile "(lambda (x) (lambda () (let ((alias x)) (lambda () (+ x alias)))))"
          functions = Map.elems (programFuns program)
          captures = Set.fromList $ concatMap (Map.elems . funCaptures) functions
          copies = [(dst, src) | fun <- functions, I.Copy dst src <- funCode fun]
      case (concatMap funArgs functions, copies) of
        ([original], [(alias, source)]) -> do
          programRegNames program `shouldBe` Map.fromList [(original, "x"), (alias, "alias")]
          Set.member source captures `shouldBe` True
        _ -> expectationFailure "expected one parameter and one copied binding"
      Set.size captures `shouldBe` 3
      Set.intersection captures (Map.keysSet $ programRegNames program) `shouldBe` Set.empty

  describe "returned result registers" $ do
    it "returns the initialized binding register without an additional result copy" $ do
      let (result, program, code) = compile "(let ((x 41)) x)"
      case code of
        [I.LdInt value 41, I.Copy binding source] -> do
          (source, result) `shouldBe` (value, binding)
          binding `shouldNotBe` value
          programLocals program `shouldBe` Set.fromList [value, binding]
        _ -> expectationFailure "binding initialization or returned register is incorrect"

    it "reuses one localized immutable capture across reads" $ do
      let (_, program, _) = compile "(lambda (x) (lambda () (+ x x)))"
          inner = programFuns program Map.! I.FunID 1
      Map.size (funCaptures inner) `shouldBe` 1
      case (Map.elems $ funCaptures inner, funCode inner) of
        ([capt], [I.Add dst left right, I.Ret result]) ->
          (left, right, result) `shouldBe` (capt, capt, dst)
        _ -> expectationFailure "capture was copied or duplicated"

    it "returns the argument directly from an identity function" $ do
      let (_, ctx, _) = run "(lambda (x) x)"
          fun = onlyFunction ctx
      Set.size (funLocals fun) `shouldBe` 2
      case (funArgs fun, funCode fun) of
        ([arg], [I.Ret result]) -> (arg == result) `shouldBe` True
        _ -> expectationFailure "identity function allocated/copied a return value"

    it "uses one argument register twice without source copies" $ do
      let (_, ctx, _) = run "(lambda (x) (+ x x))"
          fun = onlyFunction ctx
      Set.size (funLocals fun) `shouldBe` 3
      case (funArgs fun, funCode fun) of
        ([arg], [I.Add dst left right, I.Ret result]) ->
          (left == arg && right == arg && dst == result && dst /= arg) `shouldBe` True
        _ -> expectationFailure "addition has redundant copies or a separate return temporary"

    it "returns the receiving closure without a copy" $ do
      let (_, ctx, _) = run "(define (self) self) self"
          fun = onlyFunction ctx
      Set.size (funLocals fun) `shouldBe` 1
      case funCode fun of
        [I.Ret result] -> (result == funClosureRcv fun) `shouldBe` True
        _ -> expectationFailure "self reference was copied"

    it "permits empty branches to return existing registers through phi" $ do
      let (closure, ctx, m) = run "(lambda (x y) (if (== x y) x y))"
          fun = onlyFunction ctx
          (equalResult, _) = invoke ctx closure [Number 4, Number 4] m
          (differentResult, _) = invoke ctx closure [Number 4, Number 9] m
      (equalResult, differentResult) `shouldBe` (Number 4, Number 9)
      case (funArgs fun, funCode fun) of
        ([x, y], [I.If _ [] [] (I.Phi dst (left, right)), I.Ret result]) ->
          (left == x && right == y && result == dst && dst /= x && dst /= y) `shouldBe` True
        _ -> expectationFailure "branches introduced copies or reused the phi destination"

    it "permits empty comparison operand blocks for immutable values" $ do
      let (_, ctx, _) = run "(lambda (x y) (if (< x y) x y))"
      case funCode (onlyFunction ctx) of
        [I.If (I.Gt [] _ _) _ _ _, I.Ret _] -> pure ()
        _ -> expectationFailure "comparison introduced operand copies"

    it "allocates the closure result in the parent and keeps function locals disjoint" $ do
      let (closureReg, ctx, code) = compile "(lambda (x) x)"
          fun = onlyFunction ctx
          parentLocals = programLocals ctx
      (parentLocals == Set.singleton closureReg) `shouldBe` True
      Set.null (Set.intersection parentLocals $ funLocals fun) `shouldBe` True
      case code of
        [I.MkClosure dst _] -> (dst == closureReg) `shouldBe` True
        _ -> expectationFailure "unexpected closure result code"

    it "preserves evaluation of discarded expressions and unary operations" $
      resultOf "(define x 1) (setq x (- (+ x 2))) (~ x)" `shouldBe` Number 2

    it "returns the RHS register from assignment" $ do
      let (dst, _, code) = compile "(define x 0) (setq x 9)"
      case code of
        [I.LdInt _ 0, I.AllocVar _ _, I.LdInt rhs 9, I.Store _ stored] ->
          (dst == rhs && stored == rhs) `shouldBe` True
        _ -> expectationFailure "assignment added a result copy"

    it "loads separate snapshots of a mutable variable around a store" $ do
      let (value, _, _) = run "(define x 1) (+ x (setq x 2))"
          (_, _, code) = compile "(define x 1) (+ x (+ (setq x 2) x))"
          loaded = [dst | I.Ld dst _ <- code]
      value `shouldBe` Number 3
      length loaded `shouldBe` 2
      Set.size (Set.fromList loaded) `shouldBe` 2
      resultOf "(define x 1) (+ x (+ (setq x 2) x))" `shouldBe` Number 5

    it "keeps captured mutable reads as fresh loads from the shared cell" $ do
      let (closure, ctx, m) = run "(define x 1) (lambda () (+ x (setq x 2)))"
          fun = onlyFunction ctx
          (value, _) = invoke ctx closure [] m
          captures = Map.elems (funCaptures fun)
      value `shouldBe` Number 3
      case [ (dst, source) | I.Ld dst source <- funCode fun ] of
        [(dst, source)] -> (source `elem` captures && dst `notElem` captures) `shouldBe` True
        _ -> expectationFailure "captured mutable reference was returned instead of loaded"

    forM_ [("(+ 5 3)", 8), ("(- 5 3)", 2), ("(* 5 3)", 15), ("(/ 6 3)", 2),
           ("(% 5 3)", 2), ("(& 5 3)", 1), ("(| 5 3)", 7), ("(<< 5 1)", 10),
           ("(>> 5 1)", 2), ("(- 5)", -5), ("(~ 5)", -6)] $ \(source, expected) ->
      it ("preserves operator " ++ source) $
        resultOf source `shouldBe` Number expected

    forM_ ["(quote symbol)", "(quote (1 . 2))", "(quote \"ab\")", "\"ab\""] $ \source ->
      it ("returns the loaded quoted value for " ++ source) $ do
        let (dst, ctx, code) = compile source
        case code of
          [I.LdQuoted loaded qid] -> do
            (dst == loaded) `shouldBe` True
            (Map.member qid $ programQuoted ctx) `shouldBe` True
          _ -> expectationFailure "quoted value has no result register"

    it "returns a fresh integer register for quoted integers" $
      resultOf "(quote 17)" `shouldBe` Number 17

    it "continues diagnosing both operands after a missing name" $
      errorCount "(+ missingLeft missingRight)" `shouldBe` 2

    it "continues diagnosing the RHS of an invalid assignment" $
      errorCount "(setq missingTarget missingValue)" `shouldBe` 2

    it "continues diagnosing later body expressions after an earlier error" $
      errorCount "missingFirst missingLast" `shouldBe` 2

    it "does not expose recovery registers as a successful program" $ do
      let (program, diagnostics) = walk $ A.Body [] (A.Symbol p "missing")
      program `shouldBe` Nothing
      length [() | DErr _ _ <- diagnostics] `shouldBe` 1

  describe "program regions" $ do
    it "keeps branch code nested and the entry region in execution order" $ do
      let (result, program, code) = compile "(define x 1) (if (< x 2) 3 4)"
      case code of
        [I.LdInt initValue 1, I.AllocVar _ source,
         I.If _ [I.LdInt left 3] [I.LdInt right 4] (I.Phi dst (left', right'))] -> do
          source `shouldBe` initValue
          (dst, left', right') `shouldBe` (result, left, right)
        _ -> expectationFailure "entry and branch code buffers were mixed"
      Set.member result (programLocals program) `shouldBe` True

    it "restores lexical bindings and retains quotes and warnings" $ do
      let source = "(define x 1) (begin (define x 2) (define x 3) (quote kept)) x"
          (_, program, _) = compile source
          (_, diagnostics) = lower source
      resultOf source `shouldBe` Number 1
      length [() | DWarn _ _ <- diagnostics] `shouldBe` 1
      Map.elems (programQuoted program) `shouldBe` [I.QSym "kept"]

  describe "structured conditions" $ do
    forM_ [("==", (==)), ("!=", (/=)), ("<", (<)), ("<=", (<=)), (">", (>)), (">=", (>=))] $ \(op, predicate) ->
      it ("evaluates " ++ op ++ " for less, equal and greater operands") $
        forM_ [(1, 2), (2, 2), (3, 2)] $ \(l, r) ->
          resultOf ("(if (" ++ op ++ " " ++ show (l :: Int) ++ " " ++ show r ++ ") 11 22)")
            `shouldBe` Number (if predicate l r then 11 else 22)

    forM_ [("and", "!=", 0), ("or", "==", 0), ("and", "==", 1), ("or", "!=", 1)] $ \(op, cmp, expected) ->
      it ("short circuits " ++ op ++ " with left " ++ cmp) $
        resultOf ("(define x 0) (if (" ++ op ++ " (" ++ cmp ++ " 1 1) (== (setq x 1) 1)) 7 8) x")
          `shouldBe` Number expected

    it "skips a trapping right operand and untaken branch" $
      resultOf "(if (and (== 1 2) (== (/ 1 0) 0)) (/ 1 0) 8)" `shouldBe` Number 8

    it "nests conditions, negation, branches and operand blocks" $
      resultOf "(if (not (or (== 1 2) (and (== 2 3) (== (/ 1 0) 0)))) (+ (if (== 4 4) 10 20) 5) 0)"
        `shouldBe` Number 15

    forM_ ["<", ">=", "==", "!=", ">", "<="] $ \op ->
      it ("preserves side-effect order for " ++ op) $
        resultOf ("(define x 0) (if (" ++ op ++ " (setq x 1) (setq x 2)) 7 8) x")
          `shouldBe` Number 2

    it "treats a non-nil value as true" $
      resultOf "(if 0 1 2)" `shouldBe` Number 1

    it "materializes a condition as a quoted symbol" $
      symbolResult "(== 1 1)" `shouldBe` "true"

  describe "functions and closures" $ do
    it "receives arguments and returns a value in execution order" $ do
      let (closure, ctx, m) = run "(lambda (x y) (+ x y))"
          (value, _) = invoke ctx closure [Number 12, Number 30] m
      value `shouldBe` Number 42

    it "uses the incoming closure for self references" $ do
      let (closure, ctx, m) = run "(define (self) self) self"
          (value, _) = invoke ctx closure [] m
      value `shouldBe` closure
      all (Map.null . funCaptures) (Map.elems $ programFuns ctx) `shouldBe` True

    it "captures the outer receiving closure in a nested lambda" $ do
      let (outer, ctx, m) = run "(define (self) (lambda () self)) self"
          (inner, m1) = invoke ctx outer [] m
          (value, _) = invoke ctx inner [] m1
      value `shouldBe` outer

    it "lets a parameter shadow the function name and restores parent names" $ do
      let (closure, ctx, m) = run "(define (self self) self) self"
          (value, _) = invoke ctx closure [Number 9] m
      value `shouldBe` Number 9
      case programCode ctx of
        [I.MkClosure dst _] -> programResult ctx `shouldBe` dst
        _ -> expectationFailure "outer self binding was not restored"

    it "retains an immutable capture after its creator returns" $ do
      let (outer, ctx, m) = run "(lambda (x) (lambda () x))"
          (inner, m1) = invoke ctx outer [Number 17] m
          (value, _) = invoke ctx inner [] m1
      value `shouldBe` Number 17

    it "propagates captures through an otherwise uninvolved intermediate function" $ do
      let (outer, ctx, m) = run "(lambda (x) (lambda () (lambda () x)))"
          (middle, m1) = invoke ctx outer [Number 42] m
          (inner, m2) = invoke ctx middle [] m1
          (value, _) = invoke ctx inner [] m2
          captures = map (Map.size . funCaptures) (Map.elems $ programFuns ctx)
      value `shouldBe` Number 42
      captures `shouldBe` [1, 1, 0]

    it "uses one capture across condition, branches and nested closures" $ do
      let (outer, ctx, m) = run "(lambda (x) (lambda () (if (== x 7) (lambda () x) (lambda () (+ x 1)))))"
          (middle, m1) = invoke ctx outer [Number 7] m
          (inner, m2) = invoke ctx middle [] m1
          (value, _) = invoke ctx inner [] m2
      value `shouldBe` Number 7
      map (Map.size . funCaptures) (Map.elems $ programFuns ctx) `shouldBe` [1, 1, 1, 0]

    it "keeps repeated activations' immutable captures independent" $ do
      let (outer, ctx, m) = run "(lambda (x) (lambda () x))"
          (a, m1) = invoke ctx outer [Number 4] m
          (b, m2) = invoke ctx outer [Number 8] m1
          (av, m3) = invoke ctx a [] m2
          (bv, _) = invoke ctx b [] m3
      (av, bv) `shouldBe` (Number 4, Number 8)

    it "does not leak function parameters or locals into parent lexical scope" $ do
      let (_, ctx, _) = compile "(lambda (x) (define hidden 1) x)"
      errorCount "(lambda (x) (define hidden 1) x) (+ x hidden)" `shouldBe` 2
      Set.size (programLocals ctx) `shouldBe` 1

  describe "mutable heap cells" $ do
    it "stores through a captured reference and marks only the original register" $ do
      let (closure, ctx, m) = run "(define x 1) (lambda () (setq x (+ x 1)))"
          (first, m1) = invoke ctx closure [] m
          (second, _) = invoke ctx closure [] m1
          captures = concatMap (Map.elems . funCaptures) (Map.elems $ programFuns ctx)
      (first, second) `shouldBe` (Number 2, Number 3)
      let cells = [dst | I.AllocVar dst _ <- programCode ctx]
      length cells `shouldBe` 1
      any (`elem` cells) captures `shouldBe` False
      Map.keys (funCaptures $ onlyFunction ctx) `shouldBe` cells

    it "shares one cell between sibling closures after the parent returns" $ do
      let (factory, ctx, m) = run "(lambda () (define x 0) (define (write) (setq x (+ x 1))) (define (read) x) (lambda (choose) (if (== choose 0) write read)))"
          (selector, m1) = invoke ctx factory [] m
          (writer, m2) = invoke ctx selector [Number 0] m1
          (reader, m3) = invoke ctx selector [Number 1] m2
          (_, m4) = invoke ctx writer [] m3
          (_, m5) = invoke ctx writer [] m4
          (value, _) = invoke ctx reader [] m5
      value `shouldBe` Number 2

    it "propagates a write-only capture through intermediate functions" $ do
      let (outer, ctx, m) = run "(define x 0) (lambda () (lambda () (setq x 9)))"
          (inner, m1) = invoke ctx outer [] m
          (value, m2) = invoke ctx inner [] m1
      value `shouldBe` Number 9
      Map.elems (heap m2) `shouldBe` [Number 9]
      map (Map.size . funCaptures) (Map.elems $ programFuns ctx) `shouldBe` [1, 1]

    it "rejects assignment to an immutable parameter" $
      errorCount "(lambda (x) (setq x 1))" `shouldBe` 1

    it "keeps shadowed mutable bindings separate from immutable parameters" $
      errorCount "(define x 1) (lambda (x) (lambda () (setq x 2)))" `shouldBe` 1

onlyFunction :: Program -> Fun
onlyFunction ctx = case Map.elems (programFuns ctx) of
  [fun] -> fun
  _ -> error "expected exactly one function"

symbolResult :: String -> String
symbolResult source = case run source of
  (Quoted qid, ctx, _) -> case (programQuoted ctx Map.! qid) of
    I.QSym symbol -> symbol
    _ -> error "expected a quoted symbol"
  _ -> error "expected a quoted value"

errorCount :: String -> Int
errorCount source = let (_, diagnostics) = lower source in
  length [() | DErr _ _ <- diagnostics]

-- Static definitions include function-entry inputs and conditional code. Every
-- RID should occur exactly once, even when only one branch executes at runtime.
codeDefinitions :: [I.Instr] -> [I.RID]
codeDefinitions = concatMap instructionDefinitions
  where
    instructionDefinitions instr = case instr of
      I.Copy dst _ -> [dst]
      I.Neg dst _ -> [dst]
      I.Add dst _ _ -> [dst]
      I.Sub dst _ _ -> [dst]
      I.Mul dst _ _ -> [dst]
      I.Div dst _ _ -> [dst]
      I.Rem dst _ _ -> [dst]
      I.BitAnd dst _ _ -> [dst]
      I.BitOr dst _ _ -> [dst]
      I.BitNot dst _ -> [dst]
      I.Shl dst _ _ -> [dst]
      I.Shr dst _ _ -> [dst]
      I.Ld dst _ -> [dst]
      I.LdInt dst _ -> [dst]
      I.LdQuoted dst _ -> [dst]
      I.Store _ _ -> []
      I.AllocVar dst _ -> [dst]
      I.Ret _ -> []
      I.CallClosure dst _ _ -> [dst]
      I.MkClosure dst _ -> [dst]
      I.If cond yes no (I.Phi dst _) ->
        conditionDefinitions cond ++ codeDefinitions yes ++ codeDefinitions no ++ [dst]
    conditionDefinitions cond = case cond of
      I.And l r -> conditionDefinitions l ++ conditionDefinitions r
      I.Or l r -> conditionDefinitions l ++ conditionDefinitions r
      I.Not value -> conditionDefinitions value
      I.Eq code _ _ -> codeDefinitions code
      I.Neq code _ _ -> codeDefinitions code
      I.Gt code _ _ -> codeDefinitions code
      I.Le code _ _ -> codeDefinitions code
