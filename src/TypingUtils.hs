module TypingUtils where

import Common
import Syntax
import Types
import TypingCtx

import Control.Monad
import Control.Monad.State
import Control.Monad.Except
import Control.Monad.Writer
import Control.Monad.Reader
import Data.Foldable
import Data.Map (Map, (!?))
import Data.Map qualified as Map
import Data.Set (Set, (\\))
import Data.Set qualified as Set
import Data.Maybe
import Optics
import Data.Kind
import GHC.Stack


class DoSubst target where
  onLt :: Subst target -> String -> Lt -> Lt
  onMonoTy :: Subst target -> String -> MonoTy -> MonoTy

instance DoSubst Lt where
  onLt (Subst subst) name or = Map.findWithDefault or name subst
  onMonoTy _ _ = id

instance DoSubst MonoTy where
  onLt _ _ = id
  onMonoTy (Subst subst) name or = Map.findWithDefault or name subst


newtype Subst target = Subst { getSubst :: Map String target }
  deriving newtype Show

mkSubst :: (MonadError String m, HasCallStack) => [String] -> [target] -> m (Subst target)
mkSubst names target = do
  unless (length names == length target) $
    throwError $ "Unexpected number of parameters from\n" <> prettyCallStack callStack
  pure $ Subst $ Map.fromList $ zip names target

mkSubst2
  :: (MonadError String m, HasCallStack)
  => [String] -> [target] -> [String] -> [target] -> m (Subst target)
mkSubst2 names1 target1 names2 target2 = do
  unless (length names1 == length target1 && length names2 == length target2) $
    throwError $ "Unexpected number of parameters from\n" <> prettyCallStack callStack
  pure $ Subst $ Map.fromList $ zip names1 target1 ++ zip names2 target2

instance DoSubst target => Apply (Subst target) Lt Lt where
  f @ arg = case arg of
    LtLocal -> LtLocal
    LtMin names -> foldr lub ltFree $ (\name -> onLt f name (ltVar name)) <$> Set.toList names

instance DoSubst target => Apply (Subst target) MonoTy MonoTy where
  f @ arg = case arg of
    TyVar name -> onMonoTy f name arg
    TyCtor ctor -> TyCtor $ f @ ctor
    TyFun MkTyFun { lt, args, res } -> TyFun MkTyFun { lt = f @ lt, args = f @ args, res = f @ res}

instance DoSubst target => Apply (Subst target) TyCtor TyCtor where
  f @ MkTyCtor { name, lt, args } = MkTyCtor { name, lt = f @ lt, args = f @ args }

instance DoSubst target => Apply (Subst target) Expr Expr where
  f @ arg = case arg of
    Const _ -> arg
    Var _ -> arg
    TLam {} -> error "TLam is not supported" -- TODO
    TApp MkTApp { lhs, ltArgs, tyArgs } -> TApp MkTApp { lhs = f @ lhs, ltArgs = f @ ltArgs, tyArgs = f @ tyArgs }
    Lam MkLam { params, body } -> Lam MkLam { params = f @ params, body = f @ body }
    App MkApp { callee, args } -> App MkApp { callee = f @ callee, args = f @ args }
    Match MkMatch { scrutinee, branches } -> Match MkMatch { scrutinee = f @ scrutinee, branches = f @ branches }

instance DoSubst target => Apply (Subst target) Param Param where
  f @ MkParam { name, ty } = MkParam { name, ty = f @ ty }

instance DoSubst target => Apply (Subst target) Branch Branch where
  f @ MkBranch { ctorName, varPatterns, body } = MkBranch { ctorName, varPatterns, body = f @ body }


infix 5 `lub`
class LeastUpperBound ty where
  type LubC ty :: Constraint
  lub :: (LubC ty, HasCallStack) => ty -> ty -> ty

instance LeastUpperBound Lt where
  type LubC Lt = ()
  lub LtLocal _ = LtLocal
  lub _ LtLocal = LtLocal
  lub (LtMin names1) (LtMin names2) = LtMin (names1 `Set.union` names2)

instance LeastUpperBound MonoTy where
  type LubC MonoTy = (?tyCtx :: TyCtx)
  lub var@(TyVar name1) (TyVar name2)
    | name1 == name2 = var
    | otherwise = ?tyCtx `lookupBound` name1 `lub` ?tyCtx `lookupBound` name2
  lub
    (TyCtor MkTyCtor { name = name1, lt = lt1, args = args1 })
    (TyCtor MkTyCtor { name = name2, lt = lt2, args = args2 })
    | name1 == name2 && args1 == args2 =
      TyCtor MkTyCtor { name = name1, lt = lt1 `lub` lt2, args = args1 }
  lub
    (TyFun MkTyFun { lt = lt1, args = args1, res = res1 })
    (TyFun MkTyFun { lt = lt2, args = args2, res = res2 })
    | length args1 == length args2 =
      TyFun MkTyFun 
      { lt = lt1 `lub` lt2
      , args = zipWith glb args1 args2, res = res1 `lub` res2 
      }
  lub ty1 ty2 =
    tyAnyOf $ lubAll (ltsOf ty1) `lub` lubAll (ltsOf ty2)

lubAll :: Foldable f => f Lt -> Lt
lubAll = foldr lub bot


infix 5 `glb`
class GreatestLowerBound ty where
  type GlbC ty :: Constraint
  glb :: (GlbC ty, HasCallStack) => ty -> ty -> ty

instance GreatestLowerBound Lt where
  type GlbC Lt = ()
  glb LtLocal l = l
  glb l LtLocal = l
  glb (LtMin l) (LtMin r) = LtMin (l `Set.intersection` r)

instance GreatestLowerBound MonoTy where
  type GlbC MonoTy = (?tyCtx :: TyCtx)
  glb var@(TyVar name1) (TyVar name2)
    | name1 == name2 = var
    | otherwise = ?tyCtx `lookupBound` name1 `glb` ?tyCtx `lookupBound` name2
  glb
    (TyCtor MkTyCtor { name = name1, lt = lt1, args = args1 })
    (TyCtor MkTyCtor { name = name2, lt = lt2, args = args2 })
    | name1 == name2 && args1 == args2 =
      TyCtor MkTyCtor { name = name1, lt = lt1 `glb` lt2, args = args1 }
  glb
    (TyFun MkTyFun { lt = lt1, args = args1, res = res1 })
    (TyFun MkTyFun { lt = lt2, args = args2, res = res2 })
    | length args1 == length args2 =
      TyFun MkTyFun 
      { lt = lt1 `glb` lt2
      , args = zipWith lub args1 args2, res = res1 `glb` res2 
      }
  glb ty1 ty2 =
    tyNothingOf $ glbAll (ltsOf ty1) `glb` glbAll (ltsOf ty2)

glbAll :: Foldable f => f Lt -> Lt
glbAll = foldr glb top


class MonadFresh res m where
  fresh :: m res

runFreshT :: Functor m => StateT Int m a -> m a
runFreshT = fmap fst . flip runStateT 0

instance Monad m => MonadFresh LtName (StateT Int m) where
  fresh = do
    curr <- get
    modify' (+1)
    pure $ "$l" <> show curr


infix 6 `subTyOf`
subTyOf :: (?tyCtx :: TyCtx) => MonoTy -> MonoTy -> Bool
subTyOf = curry \case
  (ty, TyCtor MkTyCtor { name = "Any", lt = lt2 }) ->
    lubAll (ltsOf ty) `subLtOf` lt2

  (TyCtor MkTyCtor { name = "Nothing", lt = lt2}, ty) ->
    lt2 `subLtOf` lubAll (ltsOf ty)

  (TyVar name1, TyVar name2) -> name1 == name2

  (TyVar name1, ty) -> (?tyCtx `lookupBound` name1) `subTyOf` ty

  ( TyCtor MkTyCtor { name = ctor1, lt = lt1, args = args1 },
    TyCtor MkTyCtor { name = ctor2, lt = lt2, args = args2 } ) ->
    ctor1 == ctor2 && lt1 `subLtOf` lt2 && args1 == args2

  ( TyFun MkTyFun { lt = lt1, args = args1, res = res1 },
    TyFun MkTyFun { lt = lt2, args = args2, res = res2 } ) -> and
    [ length args1 == length args2
    , and $ zipWith subTyOf args2 args1
    , lt1 `subLtOf` lt2
    , res1 `subTyOf` res2
    ]

  _ -> False

subTySchemaOf :: TySchema -> TySchema -> Bool
subTySchemaOf
  MkTySchema{ ltParams = ltParams1, tyParams = tyParams1, ty = ty1 }
  MkTySchema{ ltParams = ltParams2, tyParams = tyParams2, ty = ty2 } =
  let ?tyCtx = TyCtxTy <$> tyParams2 in
  ltParams1 == ltParams2 && tyParams1 == tyParams2 && ty1 `subTyOf` ty2

subLtOf :: (?tyCtx :: TyCtx) => Lt -> Lt -> Bool
subLtOf = curry \case
  (LtMin lts1, lt2@(LtMin lts2)) -> flip all lts1 \name ->
    name `Set.member` lts2 || (?tyCtx `lookupBound` name) `subLtOf` lt2
  (lt1, lt2) -> lt1 == ltFree || lt2 == LtLocal || lt1 == lt2

eliminateLts
  :: MonadError String m 
  => Set LtName -> Lt -> Maybe PositionSign 
  -> MonoTy -> m MonoTy
eliminateLts targetNames upperBound currSign = \case
  TyVar name -> pure $ TyVar name
  TyCtor MkTyCtor { name, lt, args } -> do
    lt' <- approximate lt
    args' <- mapM (rec Nothing) args
    pure $ TyCtor MkTyCtor { name, lt = lt', args = args' }
  TyFun MkTyFun { lt, args, res } -> do
    lt' <- approximate lt
    args' <- mapM (rec (changeSign <$> currSign)) args
    res' <- rec currSign res
    pure $ TyFun MkTyFun { lt = lt', args = args', res = res' }
  where
    rec = eliminateLts targetNames upperBound

    approximateName name
      | name `Set.notMember` targetNames = pure $ ltVar name
      | otherwise = case currSign of
        Nothing -> throwError "Cannot leak existential lifetime"
        Just PositivePos -> pure upperBound
        Just NegativePos -> pure ltFree

    approximate = \case
      LtLocal -> pure $ LtLocal
      LtMin (Set.toList -> names) -> lubAll <$> mapM approximateName names

paramsToTyCtxEntry :: Param -> TyCtxEntry
paramsToTyCtxEntry MkParam { name, ty } = 
  TyCtxVar MkTyCtxVar { name, tySchema = emptyTySchema ty }

ensureMonoTy :: (HasCallStack, MonadError String m) => TySchema -> m MonoTy
ensureMonoTy = \case
  MkTySchema { ltParams = [], tyParams = [], ty } -> pure ty
  schema -> throwError $ "Expected mono type, got " <> show schema <> " at\n" <> prettyCallStack callStack

freeVarsOf :: HasCallStack => Expr -> Set VarName
freeVarsOf = \case
  Const _ -> Set.empty
  Var name -> Set.singleton name
  TLam MkTLam { body } -> freeVarsOf body
  TApp MkTApp { lhs } -> freeVarsOf lhs
  Lam MkLam { params, body } ->
    freeVarsOf body \\ toSetOf (folded % #name) params
  App MkApp { callee, args } ->
    freeVarsOf callee <> foldMap freeVarsOf args
  Match MkMatch { scrutinee, branches } ->
    freeVarsOf scrutinee <> flip foldMap branches \MkBranch{ varPatterns, body } ->
      freeVarsOf body \\ Set.fromList varPatterns

data PositionSign = PositivePos | NegativePos deriving Eq

changeSign :: PositionSign -> PositionSign
changeSign = \case PositivePos -> NegativePos; NegativePos -> PositivePos

freeLtVarsOf
  :: (HasCallStack, ?tyCtx :: TyCtx)
  => MonoTy -> Set LtName
freeLtVarsOf ty = folded % _LtMin % folded `toSetOf` ltsOf ty

class LifetimesOf ty where
  ltsOf
    :: (HasCallStack, ?tyCtx :: TyCtx)
    => ty -> Set Lt

instance LifetimesOf ty => LifetimesOf [ty] where
  ltsOf tys = fold $ ltsOf <$> tys

instance LifetimesOf TySchema where
  ltsOf MkTySchema{ ltParams, tyParams, ty } =
    let ?tyCtx = filterVars (each % #name `toSetOf` tyParams) ?tyCtx in
    flip foldMap (ltsOf ty :: Set Lt) \case
      LtMin names -> Set.singleton $ LtMin (names \\ Set.fromList ltParams)
      lt -> Set.singleton lt

instance LifetimesOf MonoTy where
  ltsOf monoTy = execWriter $ go monoTy
    where
      go = \case
        TyVar name -> runExceptT (?tyCtx `lookupBound` name) >>= \case
          Left _ -> pure () -- ignore bounds of unknown type parameters
          Right bound -> go bound
        TyCtor MkTyCtor { lt, args } -> do
          tell $ Set.singleton lt
          forM_ args go
        TyFun MkTyFun { lt } ->
          tell $ Set.singleton lt

freeTyVarsAt :: MonoTy -> PositionSign -> Set TyName
freeTyVarsAt ty expectedSign = execWriter (ty `goAt` PositivePos)
  where
    goAt :: MonadWriter (Set TyName) m => MonoTy -> PositionSign -> m ()
    goAt ty currSign = case ty of
      TyVar name ->
        when (currSign == expectedSign) $
          tell $ Set.singleton name
      TyCtor MkTyCtor { args } -> do
        forM_ args (`goAt` currSign)
        forM_ args (`goAt` changeSign currSign)
      TyFun MkTyFun { args, res } -> do
        forM_ args (`goAt` changeSign  currSign)
        res `goAt` currSign

freeTyVars :: MonoTy -> Set TyName
freeTyVars ty = ty `freeTyVarsAt` PositivePos <> ty `freeTyVarsAt` NegativePos
