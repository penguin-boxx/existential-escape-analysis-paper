module Types where

import Common

import Data.Char
import Data.Data
import Data.Function
import Data.Typeable
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Map (Map)
import Data.List qualified as List
import Text.PrettyPrint.GenericPretty
import Optics

type TyName = String
type LtName = String
type OpName = String

-- | Lifetimes.
data Lt
  = LtLocal
  | LtMin (Set LtName) -- size == 0 ==> LtFree; size == 1 ==> LtVar
  deriving stock (Eq, Ord, Data, Generic)
  deriving Out via ShowOut Lt

ltVar :: LtName -> Lt
ltVar = LtMin . Set.singleton

ltLocal :: Lt
ltLocal = LtLocal

ltFree :: Lt
ltFree = LtMin Set.empty

ltMin :: Foldable f => f LtName -> Lt
ltMin = LtMin . foldMap Set.singleton

instance Show Lt where
  show = \case
    LtLocal -> "local"
    LtMin set
      | null set -> "free"
      | otherwise -> List.intercalate "+" (Set.toAscList set)

data MonoTy = TyVar TyName | TyCtor TyCtor | TyFun TyFun
  deriving stock (Eq, Ord, Data, Generic)
  deriving Out via ShowOut MonoTy

instance Show MonoTy where
  show = \case
    TyVar name -> name
    TyCtor ctor -> show ctor
    TyFun fun -> show fun

data TyCtor = MkTyCtor { name :: TyName, lt :: Lt, args :: [MonoTy] }
  deriving stock (Eq, Ord, Data, Generic)
  deriving Out via ShowOut TyCtor

instance Show TyCtor where
  show MkTyCtor { name, lt, args } =
    let args' = if null args then "" else "<" ++ List.intercalate ", " (show <$> args) ++ ">" in
    name <> args' <> "'" <> show lt

data TyFun = MkTyFun
  { lt :: Lt
  , args :: [MonoTy]
  , res :: MonoTy
  }
  deriving stock (Eq, Ord, Data, Generic)
  deriving Out via ShowOut TyFun

instance Show TyFun where
  show MkTyFun { lt, args, res } = concat
    [ "(" <> List.intercalate ", " (show <$> args) <> ")"
    , "'" <> show lt
    , " -> " <> show res
    ]

data TyParam = MkTyParam { name :: TyName, bound :: MonoTy }
  deriving stock (Eq, Ord, Data, Generic)
  deriving Out via ShowOut TyParam

instance Show TyParam where
  show MkTyParam { name, bound } =
    name <> " <: " <> show bound

data TySchema = MkTySchema
  { ltParams :: [LtName]
  , tyParams :: [TyParam]
  , ty :: MonoTy
  }
  deriving stock (Eq, Ord, Data, Generic)
  deriving Out via ShowOut TySchema

instance Show TySchema where
  show MkTySchema { ltParams, tyParams, ty } = concat
    [ if null ltParams && null tyParams then "" else "forall"
    , if null ltParams then "" else "[" <> List.intercalate ", " ltParams <> "]"
    , if null tyParams then "" else "<" <> List.intercalate ", " (show <$> tyParams) <> "> "
    , show ty
    ]

emptyTySchema :: MonoTy -> TySchema
emptyTySchema = MkTySchema [] []

class Top ty where
  top :: ty
instance Top Lt where
  top = ltLocal
instance Top TyCtor where
  top = tyAnyOf top
instance Top MonoTy where
  top = TyCtor top

class AnyOf ty where
  tyAnyOf :: Lt -> ty
instance AnyOf TyCtor where
  tyAnyOf lt = MkTyCtor { name = "Any", lt, args = [] }
instance AnyOf MonoTy where
  tyAnyOf = TyCtor . tyAnyOf

class Bot ty where
  bot :: ty
instance Bot Lt where
  bot = ltFree
instance Bot TyCtor where
  bot = tyNothingOf bot
instance Bot MonoTy where
  bot = TyCtor bot

class NothingOf ty where
  tyNothingOf :: Lt -> ty
instance NothingOf TyCtor where
  tyNothingOf lt = MkTyCtor { name = "Nothing", lt, args = [] }
instance NothingOf MonoTy where
  tyNothingOf = TyCtor . tyNothingOf

makePrisms ''Lt
makePrisms ''MonoTy
