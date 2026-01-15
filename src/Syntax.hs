module Syntax where

import Common
import Types

import Data.Data
import Data.Typeable
import Text.PrettyPrint.GenericPretty
import Optics

type VarName = String
type CtorName = String

data Expr
  = Const Int -- for examples
  | Var VarName
  | TLam TLam
  | TApp TApp
  | Lam Lam
  | App App
  | Match Match
  deriving stock (Eq, Ord, Data, Generic)
  deriving anyclass Out
  deriving Show via OutShow Expr

data TLam = MkTLam { ltParams :: [LtName], tyParams :: [TyParam], body :: Expr }
  deriving stock (Eq, Ord, Data, Generic)
  deriving anyclass Out
  deriving Show via OutShow TLam

data TApp = MkTApp { lhs :: Expr, ltArgs :: [Lt], tyArgs :: [MonoTy] }
  deriving stock (Eq, Ord, Data, Generic)
  deriving anyclass Out
  deriving Show via OutShow TApp

data Lam = MkLam { params :: [Param], body :: Expr }
  deriving stock (Eq, Ord, Data, Generic)
  deriving anyclass Out
  deriving Show via OutShow Lam

data Param = MkParam { name :: VarName, ty :: MonoTy }
  deriving stock (Eq, Ord, Data, Generic)
  deriving anyclass Out
  deriving Show via OutShow Param

data App = MkApp { callee :: Expr, args :: [Expr] }
  deriving stock (Eq, Ord, Data, Generic)
  deriving anyclass Out
  deriving Show via OutShow App

data Match = MkMatch { scrutinee :: Expr, branches :: [Branch] }
  deriving stock (Eq, Ord, Data, Generic)
  deriving anyclass Out
  deriving Show via OutShow Match

data Branch = MkBranch
  { ctorName :: CtorName
  , varPatterns :: [VarName]
  , body :: Expr
  }
  deriving stock (Eq, Ord, Data, Generic)
  deriving anyclass Out
  deriving Show via OutShow Branch

data Decl
  = DataDecl DataDecl
  | VarDecl VarDecl
  | FunDecl FunDecl
  deriving stock (Eq, Ord, Data, Generic)
  deriving anyclass Out
  deriving Show via OutShow Decl

data DataDecl = MkDataDecl
  { tyName :: TyName
  , tyParams :: [TyName]
  , dataCtors :: [DataCtor]
  }
  deriving stock (Eq, Ord, Data, Generic)
  deriving anyclass Out
  deriving Show via OutShow DataDecl

data DataCtor = MkDataCtor
  { ctorName :: CtorName
  , ltParams :: [LtName]
  , params :: [MonoTy]
  }
  deriving stock (Eq, Ord, Data, Generic)
  deriving anyclass Out
  deriving Show via OutShow DataCtor

data VarDecl = MkVarDecl
  { name :: VarName
  , body :: Expr
  , expectedTy :: Maybe TySchema
  }
  deriving stock (Eq, Ord, Data, Generic)
  deriving anyclass Out
  deriving Show via OutShow VarDecl

data FunDecl = MkFunDecl
  { name :: VarName
  , ltParams :: [LtName]
  , tyParams :: [TyParam]
  , params :: [Param]
  , body :: Expr
  , resTy :: MonoTy
  }
  deriving stock (Eq, Ord, Data, Generic)
  deriving anyclass Out
  deriving Show via OutShow FunDecl

type Prog = [Decl]

makePrisms ''Decl
