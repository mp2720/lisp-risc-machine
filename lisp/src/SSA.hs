{-# LANGUAGE TemplateHaskell #-}
module SSA (
  Program(..), Fun(..),
  FID(..), RID(..), QID(..),
  Instr(..), Cond(..), Phi(..),
  Quoted(..), QArg(..),
  walk
) where

import qualified AST as A
import Control.Monad(forM_, void, when)
import Data.Char(ord)
import Data.Map(Map)
import qualified Data.Map as Map
import DefsMap(DefsMap(..), newDef)
import Diagnostics(Diagn(..), P)
import Lens(Lens, over, field, zoom)
import Parse.SExpr(SExpr(..))
import State
import Data.Set(Set)
import qualified Data.Set as Set
import Text.Printf(printf)

-- | ID of a function
data FID = FunID Int deriving (Eq, Ord, Show)
-- | ID of a register variable
data RID = RegID Int deriving (Eq, Ord, Show)
-- | ID of a quoted expr
data QID = QuotedID Int deriving (Eq, Ord, Show)

data Phi = Phi RID (RID, RID) deriving (Eq, Show)

data Instr
  = Neg         RID RID
  | Add         RID RID RID
  | Sub         RID RID RID
  | Mul         RID RID RID
  | Div         RID RID RID
  | Rem         RID RID RID
  | BitAnd      RID RID RID
  | BitOr       RID RID RID
  | BitNot      RID RID
  | Shl         RID RID RID
  | Shr         RID RID RID
  | Copy        RID RID
  | Ld          RID RID
  | LdInt       RID Int
  | LdQuoted    RID QID
  | Store       RID RID
  | AllocVar    RID RID
  | Ret         RID
  | CallClosure RID RID [RID]
  | MkClosure   RID FID -- implicitly propagates captured locals
  | If          Cond [Instr] [Instr] Phi
  deriving (Eq, Show)

data Cond
  = And Cond Cond
  | Or  Cond Cond
  | Not Cond
  | Eq  [Instr] RID RID
  | Neq [Instr] RID RID
  | Gt  [Instr] RID RID
  | Le  [Instr] RID RID
  deriving (Eq, Show)

data Quoted
  = QCons QArg QArg
  | QSym  String
  deriving (Eq, Ord, Show)

data QArg
  = QInt Int
  | QRef Quoted
  deriving (Eq, Ord, Show)

data Program = Program {
  programLocals   :: Set RID,
  programCode     :: [Instr],
  programResult   :: RID,
  -- | Original register to name map.
  programRegNames :: Map RID String,
  programFuns     :: Map FID Fun,
  programQuoted   :: Map QID Quoted
} deriving (Eq, Show)

data Fun = Fun {
  funName       :: Maybe String,
  -- | Includes arguments, closures, and captures' local counterparts.
  funLocals     :: Set RID,
  funArgs       :: [RID],
  -- | The closure which was used to call this function.
  funClosureRcv :: RID,
  -- | Immediate-parent local -> this function's capture register.
  funCaptures   :: Map RID RID,
  funCode       :: [Instr]
} deriving (Eq, Show)

walk :: A.Body -> (Maybe Program, [Diagn])
walk body =
  let (result, ctx) = runState (walkBody body) emptyCtx
      block = ctxBlock ctx
      diagnostics = reverse $ ctxDiagn ctx
      program = Program {
        programLocals   = blkLocals block,
        programCode     = reverse $ blkCode block,
        programResult   = result,
        programRegNames = ctxRegNames ctx,
        programFuns     = defsMap $ ctxFuns ctx,
        programQuoted   = defsMap $ ctxQuoted ctx
      }
  in (if any isError diagnostics then Nothing else Just program, diagnostics)
  where
    isError (DErr _ _) = True
    isError (DWarn _ _) = False

data Block = Block {
  blkLocals   :: Set RID,
  blkCaptures :: Map RID RID,
  -- | Reversed
  blkCode     :: [Instr]
}

type LexLevel = Int

data Ctx = Ctx {
  ctxDiagn     :: [Diagn],
  ctxFuns      :: DefsMap FID Fun,
  ctxRegs      :: DefsMap RID (),
  ctxRegNames  :: Map RID String,
  -- | Keeps original registers, not captures.
  ctxVars      :: Set RID,
  ctxQuotedMap :: Map Quoted QID,
  ctxQuoted    :: DefsMap QID Quoted,
  ctxNamedDefs :: Map String (RID, LexLevel, P),
  ctxLexLevel  :: LexLevel,
  ctxBlock     :: Block
}

emptyBlock :: Block
emptyBlock = Block Set.empty Map.empty []

emptyCtx :: Ctx
emptyCtx = Ctx {
  ctxDiagn     = [],
  ctxFuns      = DefsMap 0 FunID Map.empty,
  ctxRegs      = DefsMap 0 RegID Map.empty,
  ctxRegNames  = Map.empty,
  ctxVars      = Set.empty,
  ctxQuotedMap = Map.empty,
  ctxQuoted    = DefsMap 0 QuotedID Map.empty,
  ctxNamedDefs = Map.empty,
  ctxLexLevel  = 0,
  ctxBlock     = emptyBlock
}

ctxFunsL :: Lens Ctx (DefsMap FID Fun)
ctxFunsL = $(field 'ctxFuns)

ctxRegsL :: Lens Ctx (DefsMap RID ())
ctxRegsL = $(field 'ctxRegs)

ctxRegNamesL :: Lens Ctx (Map RID String)
ctxRegNamesL = $(field 'ctxRegNames)

ctxVarsL :: Lens Ctx (Set RID)
ctxVarsL = $(field 'ctxVars)

ctxBlockL :: Lens Ctx Block
ctxBlockL = $(field 'ctxBlock)

blkLocalsL :: Lens Block (Set RID)
blkLocalsL = $(field 'blkLocals)

blkCodeL :: Lens Block [Instr]
blkCodeL = $(field 'blkCode)

blkCapturesL :: Lens Block (Map RID RID)
blkCapturesL = $(field 'blkCaptures)

ctxDiagnL :: Lens Ctx [Diagn]
ctxDiagnL = $(field 'ctxDiagn)

ctxNamedDefsL :: Lens Ctx (Map String (RID, LexLevel, P))
ctxNamedDefsL = $(field 'ctxNamedDefs)

ctxQuotedL :: Lens Ctx (DefsMap QID Quoted)
ctxQuotedL = $(field 'ctxQuoted)

ctxQuotedMapL :: Lens Ctx (Map Quoted QID)
ctxQuotedMapL = $(field 'ctxQuotedMap)

whenJust :: Applicative m => Maybe a -> (a -> m ()) -> m ()
whenJust mb f = case mb of
  Nothing -> pure ()
  Just a -> f a

report :: Diagn -> State Ctx ()
report d = modifyState $ over ctxDiagnL (d:)

newNamed :: String -> P -> RID -> State Ctx ()
newNamed name p rid = do
  lv <- ctxLexLevel <$> getState
  defs <- ctxNamedDefs <$> getState

  whenJust (Map.lookup name defs) $ \(_, defLv, pp) ->
    when (defLv == lv) $ do
      report $ DWarn p $ printf
        "definition of `%s` shadows the existing one (previously defined at %s)"
        name
        (show pp)

  modifyState $ over ctxNamedDefsL (Map.insert name (rid, lv, p))
  modifyState $ over ctxRegNamesL (Map.insertWith (\_ old -> old) rid name)

newLocalReg :: State Ctx RID
newLocalReg = do
  rid <- zoom ctxRegsL (State (newDef ()))
  modifyState $ over (ctxBlockL . blkLocalsL) (Set.insert rid)
  pure rid

lookupNamed :: String -> State Ctx (Maybe RID)
lookupNamed name = do
  defs <- ctxNamedDefs <$> getState
  pure $ (\(rid, _, _) -> rid) <$> Map.lookup name defs

lookupNamedOrErr :: P -> String -> State Ctx (Maybe RID)
lookupNamedOrErr p name = do
  mbRID <- lookupNamed name
  case mbRID of
    Just rid -> pure $ Just rid
    Nothing -> do
      report $ DErr p (printf "name `%s` not found" name)
      return Nothing

lookupVarOrErr :: P -> String -> State Ctx (Maybe RID)
lookupVarOrErr p name = do
  mbRID <- lookupNamedOrErr p name
  vars <- ctxVars <$> getState
  case mbRID of
    Nothing -> pure Nothing
    Just rid -> if Set.member rid vars
      then pure $ Just rid
      else do
        report $ DErr p (printf "`%s` is not a mutable variable" name)
        return Nothing

localize :: RID -> State Ctx RID
localize orig = do
  block <- ctxBlock <$> getState
  if Set.member orig (blkLocals block)
  then pure orig
  else case Map.lookup orig (blkCaptures block) of
    Just local -> pure local
    Nothing -> do
      local <- newLocalReg
      modifyState $ over (ctxBlockL . blkCapturesL) (Map.insert orig local)
      return local

-- | Returns original register associated with the given name and its local capture counterpart.
lookupCapturing :: State Ctx (Maybe RID) -> State Ctx (Maybe (RID, RID))
lookupCapturing lk = do
  mbRID <- lk
  traverse (\orig -> (orig,) <$> localize orig) mbRID

bindQuoted :: Quoted -> State Ctx QID
bindQuoted q = do
  qmap <- ctxQuotedMap <$> getState
  case Map.lookup q qmap of
    Just qid -> pure qid
    Nothing -> do
      qid <- zoom ctxQuotedL (State (newDef q))
      modifyState $ over ctxQuotedMapL (Map.insert q qid)
      return qid

emit :: Instr -> State Ctx ()
emit instr = modifyState $ over (ctxBlockL . blkCodeL) (instr:)

emitResult :: (RID -> Instr) -> State Ctx RID
emitResult instr = do
  dst <- newLocalReg
  emit $ instr dst
  return dst

loadQuoted :: Quoted -> State Ctx RID
loadQuoted quoted = do
  qid <- bindQuoted quoted
  emitResult $ \dst -> LdQuoted dst qid

loadQuotedSymbol :: String -> State Ctx RID
loadQuotedSymbol = loadQuoted . QSym

lexScoped :: State Ctx r -> State Ctx r
lexScoped scoped = State $ \ctx ->
  let lv = ctxLexLevel ctx in
  let defs = ctxNamedDefs ctx in
  let (r, ctx') = runState scoped ctx{ctxLexLevel = lv + 1} in
  (r, ctx'{ctxLexLevel = lv, ctxNamedDefs = defs})

buildBlock :: State Ctx r -> State Ctx (r, [Instr])
buildBlock action = State $ \ctx ->
  let parent = ctxBlock ctx in
  let (r, ctx') = runState action ctx{ctxBlock = parent{blkCode = []}} in
  let block = ctxBlock ctx' in
  ((r, reverse $ blkCode block), ctx'{ctxBlock = block{blkCode = blkCode parent}})

walkFun :: P -> Maybe String -> [String] -> A.Body -> State Ctx RID
walkFun p mbName params aBody = do
  ((closureRcv, args), body) <- functionBody $ do
    closureRcv <- newLocalReg
    whenJust mbName $ \name -> newNamed name p closureRcv
    args <- traverse newArg params
    ret <- walkBody aBody
    emit $ Ret ret
    return (closureRcv, args)

  captures <- propagateCaptures (blkCaptures body)
  let child = Fun {
    funName       = mbName,
    funLocals     = blkLocals body,
    funArgs       = args,
    funClosureRcv = closureRcv,
    funCaptures   = captures,
    funCode       = reverse $ blkCode body
  }
  childFID <- zoom ctxFunsL (State (newDef child))
  emitResult $ \dst -> MkClosure dst childFID
  where
    newArg name = do
      reg <- newLocalReg
      newNamed name p reg
      return reg

    functionBody :: State Ctx r -> State Ctx (r, Block)
    functionBody f = State $ \ctx ->
      let (r, ctx') = runState (lexScoped f) ctx{ctxBlock = emptyBlock} in
      ((r, ctxBlock ctx'), ctx'{ctxBlock = ctxBlock ctx})

    propagateCaptures :: Map RID RID -> State Ctx (Map RID RID)
    propagateCaptures childCapts =
      Map.fromList <$> traverse inherit (Map.toAscList childCapts)
      where
        inherit (src, childLocal) = do
          parentLocal <- localize src
          return (parentLocal, childLocal)

mkQCons :: SExpr t -> SExpr t -> Quoted
mkQCons car cdr =
  let qCar = mkQArg car in
  let qCdr = mkQArg cdr in
  QCons qCar qCdr

mkQArg :: SExpr t -> QArg
mkQArg (SSymbol _ sym)   = QRef $ QSym sym
mkQArg (SCons _ car cdr) = QRef $ mkQCons car cdr
mkQArg (SInt _ int)      = QInt int
mkQArg (SString _ s)     = QRef $ mkQStr s

mkQStr :: String -> Quoted
mkQStr []     = QSym "nil"
mkQStr (c:cs) = QCons (QInt $ ord c) (QRef $ mkQStr cs)

walkBody :: A.Body -> State Ctx RID
walkBody (A.Body defExprs expr) = do
  forM_ defExprs walkDefExpr
  walkExpr expr

walkDefExpr :: A.DefExpr -> State Ctx ()
walkDefExpr (A.Expr _ expr) = void $ walkExpr expr

walkDefExpr (A.DefFun p name params body) = do
  closureReg <- walkFun p (Just name) params body
  newNamed name p closureReg

walkDefExpr (A.DefVar p name aExpr) = do
  valReg <- walkExpr aExpr
  ptrReg <- newLocalReg
  newNamed name p ptrReg
  modifyState $ over ctxVarsL (Set.insert ptrReg)
  emit $ AllocVar ptrReg valReg

walkExpr :: A.Expr -> State Ctx RID
walkExpr (A.Quote _ sExpr) =
  case mkQArg sExpr of
    QInt int -> emitResult $ \dst -> LdInt dst int
    QRef quoted -> loadQuoted quoted

walkExpr (A.If _ aCond aThen aElse) = do
  cond <- walkExprCond aCond
  (thenDst, thenCode) <- buildBlock (walkExpr aThen)
  (elseDst, elseCode) <- buildBlock (walkExpr aElse)
  emitResult $ \dst -> If cond thenCode elseCode (Phi dst (thenDst, elseDst))

walkExpr (A.Lambda p params body) =
  walkFun p Nothing params body

walkExpr (A.App _ receiver aArgs) = do
  closure <- walkExpr receiver
  args <- traverse walkExpr aArgs
  emitResult $ \dst -> CallClosure dst closure args

walkExpr (A.Begin _ body) = lexScoped $ walkBody body

walkExpr (A.Cond _ aCond) = do
  cond <- walkCond aCond
  (thenDst, thenCode) <- buildBlock $ loadQuotedSymbol "true"
  (elseDst, elseCode) <- buildBlock $ loadQuotedSymbol "nil"
  emitResult $ \dst -> If cond thenCode elseCode (Phi dst (thenDst, elseDst))

walkExpr (A.Let p assigns body) = lexScoped $ do
  forM_ assigns $ \(name, expr) -> do
    value <- walkExpr expr
    binding <- emitResult $ \dst -> Copy dst value
    newNamed name p binding
  walkBody body

walkExpr (A.Setq p name aVal) = do
  mbVarRID <- lookupCapturing (lookupVarOrErr p name)
  val <- walkExpr aVal
  whenJust mbVarRID (\(_, local) -> emit $ Store local val)
  return val

walkExpr (A.Symbol p name) = do
  lkup <- lookupCapturing (lookupNamedOrErr p name)
  case lkup of
    Nothing -> newLocalReg -- recovery
    Just (orig, capt) -> do
      vars <- ctxVars <$> getState
      if Set.member orig vars
      then emitResult $ \dst -> Ld dst capt
      else pure capt

walkExpr (A.IntLit _ int) =
  emitResult $ \dst -> LdInt dst int

walkExpr (A.StrLit _ s) = loadQuoted $ mkQStr s

walkExpr (A.Add _ l r)     = walkBinOp Add l r
walkExpr (A.Sub _ l r)     = walkBinOp Sub l r
walkExpr (A.Mul _ l r)     = walkBinOp Mul l r
walkExpr (A.Div _ l r)     = walkBinOp Div l r
walkExpr (A.Rem _ l r)     = walkBinOp Rem l r
walkExpr (A.BitAnd _ l r)  = walkBinOp BitAnd l r
walkExpr (A.BitOr _ l r)   = walkBinOp BitOr l r
walkExpr (A.Shl _ l r)     = walkBinOp Shl l r
walkExpr (A.Shr _ l r)     = walkBinOp Shr l r
walkExpr (A.Neg _ opnd)    = walkUnOp Neg opnd
walkExpr (A.BitNot _ opnd) = walkUnOp BitNot opnd

walkBinOp :: (RID -> RID -> RID -> Instr) -> A.Expr -> A.Expr -> State Ctx RID
walkBinOp ctor aLeft aRight = do
  left <- walkExpr aLeft
  right <- walkExpr aRight
  emitResult $ \dst -> ctor dst left right

walkUnOp :: (RID -> RID -> Instr) -> A.Expr -> State Ctx RID
walkUnOp ctor aOpnd = do
  opnd <- walkExpr aOpnd
  emitResult $ \dst -> ctor dst opnd

walkExprCond :: A.Expr -> State Ctx Cond
walkExprCond (A.Cond _ cond) = walkCond cond
walkExprCond aExpr = do
  ((val, nil), code) <- buildBlock $ do
    val <- walkExpr aExpr
    nil <- loadQuotedSymbol "nil"
    return (val, nil)
  return $ Neq code val nil

walkCond :: A.Cond -> State Ctx Cond
walkCond (A.And l r)   = And <$> walkExprCond l <*> walkExprCond r
walkCond (A.Or l r)    = Or <$> walkExprCond l <*> walkExprCond r
walkCond (A.Not aOpnd) = Not <$> walkExprCond aOpnd
walkCond (A.Eq l r)    = walkComp Eq l r
walkCond (A.Neq l r)   = walkComp Neq l r
walkCond (A.Gt l r)    = walkComp Gt l r
walkCond (A.Le l r)    = walkComp Le l r
walkCond (A.Lt l r)    = walkCompRev Gt l r
walkCond (A.Ge l r)    = walkCompRev Le l r

walkComp :: ([Instr] -> RID -> RID -> Cond) -> A.Expr -> A.Expr -> State Ctx Cond
walkComp ctor aLeft aRight = do
  ((left, right), code) <- buildBlock $ do
    left <- walkExpr aLeft
    right <- walkExpr aRight
    return (left, right)
  return $ ctor code left right

walkCompRev :: ([Instr] -> RID -> RID -> Cond) -> A.Expr -> A.Expr -> State Ctx Cond
walkCompRev ctor = walkComp $ \code left right -> ctor code right left
