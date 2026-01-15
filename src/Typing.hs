module Typing where

import Common
import Syntax
import Types
import TypingCtx
import TypingUtils

import Control.Monad
import Control.Monad.Except
import Control.Monad.Writer
import Control.Monad.Reader
import Data.Foldable
import Data.Function (fix)
import Data.List qualified as List
import Data.Set (Set, (\\))
import Data.Set qualified as Set
import Data.Map ((!?))
import Data.Map qualified as Map
import Debug.Trace
import GHC.Stack
import Optics
import Prelude hiding (lookup)

type TypingCtx m =
  ( HasCallStack
  , ?tyCtx :: TyCtx
  , MonadError String m, MonadFresh LtName m
  )

inferExpr :: TypingCtx m => Expr -> m TySchema
inferExpr = \case
  Const _ -> pure inferConst
  Var name -> inferVar name
  TLam tlam -> inferTLam tlam
  TApp tapp -> inferTApp tapp
  Lam lam -> inferLam lam
  App app -> inferApp app
  Match match -> inferMatch match

inferConst :: TySchema
inferConst = emptyTySchema $ TyCtor MkTyCtor
  { name = "Int", lt = ltFree, args = [] }

inferVar :: TypingCtx m => VarName -> m TySchema
inferVar name = ?tyCtx `lookup` name

inferTLam :: TypingCtx m => TLam -> m TySchema
inferTLam MkTLam { ltParams, tyParams, body } = do
  let ?tyCtx = fmap TyCtxTy tyParams ++ ?tyCtx
  ty <- inferExpr body >>= ensureMonoTy
  pure MkTySchema { ltParams, tyParams, ty }

inferTApp :: TypingCtx m => TApp -> m TySchema
inferTApp MkTApp { lhs, ltArgs, tyArgs } = do
  MkTySchema { ltParams, tyParams, ty } <- inferExpr lhs
  ltSubst <- mkSubst ltParams ltArgs
  checkBounds ltSubst tyParams
  tySubst <- mkSubst (each % #name `toListOf` tyParams) tyArgs
  pure $ emptyTySchema $ tySubst @ (ltSubst @ ty)
  where
    checkBounds ltSubst tyParams =
      forM_ (zip tyParams tyArgs) \(MkTyParam { name, bound }, arg) -> do
        let bound' = ltSubst @ bound
        unless (arg `subTyOf` bound') $
          throwError $ "Type argument " <> show arg <> " is not a subtype of bound "
            <> show bound' <> " of '" <> name <> "'"

inferLam :: TypingCtx m => Lam -> m TySchema
inferLam MkLam { params, body } = do
  let ctxDiff = map paramsToTyCtxEntry params
  res <- let ?tyCtx = ctxDiff ++ ?tyCtx in inferExpr body >>= ensureMonoTy
  checkEscape res
  lt <- computeFreeLt
  pure $ emptyTySchema $ TyFun MkTyFun
    { args = each % #ty `toListOf` params
    , lt, res
    }
  where
    computeFreeLt =
      let boundVars = folded % #name `toSetOf` params in
      let lamFreeVars = freeVarsOf body \\ boundVars in
      lubAll <$> forM (Set.toList lamFreeVars) \name -> do
        tySchema :: TySchema <- ?tyCtx `lookup` name
        pure $ lubAll $ ltsOf tySchema

inferApp :: TypingCtx m => App -> m TySchema
inferApp MkApp { callee, args } = do
  MkTyFun { args = expectedArgs, res } <-
    inferExpr callee >>= ensureMonoTy >>= \case
      TyFun fun -> pure fun
      other -> throwError $ "Expected function, got " <> show other
  actualArgs <- mapM (ensureMonoTy <=< inferExpr) args
  actualArgs `checkArgsVs` expectedArgs
  pure $ emptyTySchema res

inferMatch :: TypingCtx m => Match -> m TySchema
inferMatch MkMatch { scrutinee, branches } = do
  MkTyCtor { name = tyCtor, lt, args = tyArgs } <-
    inferExpr scrutinee >>= ensureMonoTy >>= \case
      TyCtor ctor -> pure ctor
      other -> throwError $ "Expected type ctor, got " <> show other
  let ctorCandidates = ?tyCtx `lookup` tyCtor
  unless (length branches == length ctorCandidates) $
    throwError $ "Some branches are not covered of " <> show ctorCandidates
  resTys <- forM branches \MkBranch{ ctorName, varPatterns, body } -> do
    MkTyCtxCtor { ltParams, tyParams, params } <- ctorCandidates
      & List.find @[] (\MkTyCtxCtor { name } -> name == ctorName)
      & maybe (throwError $ "Ctor " <> ctorName <> " do not have expected type") pure
    existentials <- replicateM (length ltParams) fresh
    ltSubst <- mkSubst ltParams (ltVar <$> existentials)
    tySubst <- mkSubst (each % #name `toListOf` tyParams) tyArgs
    let params' = map ((tySubst @) . (ltSubst @)) params
    unless (length varPatterns == length params) $
      throwError $ "Number of var patterns mismatch for " <> ctorName
    let paramCtx = zipWith mkCtxVar varPatterns params'
    let ?tyCtx = paramCtx ++ map (mkCtxLt lt) existentials ++ ?tyCtx
    inferExpr body >>= ensureMonoTy >>= eliminateExistentials existentials lt
  when (null resTys) $
    throwError "There should be at least one branch"
  pure $ emptyTySchema $ foldr1 lub resTys
  where
    eliminateExistentials existentials lt =
      eliminateLts (Set.fromList existentials) lt (Just PositivePos)

    mkCtxLt lt name = TyCtxLt MkTyCtxLt { name, bound = lt }

checkArgsVs :: TypingCtx m => [MonoTy] -> [MonoTy] -> m ()
checkArgsVs actualArgs expectedArgs = do
  unless (length actualArgs == length expectedArgs) $
    throwError "Arguments number mismatch"
  forM_ (zip actualArgs expectedArgs) \(actual, expected) ->
    unless (actual `subTyOf` expected) $
      throwError $ "Type mismatch: " <> show actual <> " is not a subtype of "
        <> show expected <> " from \n" <> prettyCallStack callStack

checkEscape :: TypingCtx m => MonoTy -> m ()
checkEscape res =
  -- Do not consider bounds in escape checking.
  let lts = let ?tyCtx = [] in ltsOf res in
  when (LtLocal `Set.member` lts) $
    throwError $ "Tracked value escapes via return value of type " <> show res

mkCtxVar :: TyName -> MonoTy -> TyCtxEntry
mkCtxVar name ty = TyCtxVar MkTyCtxVar { name, tySchema = emptyTySchema ty }
