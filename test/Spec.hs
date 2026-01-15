import Test.HUnit

import Driver
import Parser (Parser)
import Parser qualified
import Lexer
import Types
import Typing qualified
import TypingUtils

import Control.Monad
import Control.Monad.Except
import Text.Parsec qualified as Parsec
import GHC.Stack

main :: IO ()
main = runTestTTAndExit $ TestList
  [ testBasic
  , testData
  ]

runParser :: HasCallStack => Parser a -> String -> a
runParser p s = case Parsec.runParser p () "test" (tokenize s) of
  Left err -> error $ show err 
  Right result -> result

inferExpr :: String -> TySchema
inferExpr =
  let ?tyCtx = [] in
  either error id . runExcept . runFreshT . 
  Typing.inferExpr . runParser Parser.expr

inferProg :: String -> IO ()
inferProg text =
  let prog = parseProg text in
  let tyCtx = collectDecls prog in
  void $ typecheck tyCtx prog

expected :: String -> TySchema
expected = runParser Parser.tySchema

testBasic :: Test
testBasic = TestList
  [ TestCase $ assertEqual "int" (expected "Int") $ inferExpr """
      1
      """
  , TestCase $ assertEqual "fun" (expected "(Int) -> Int") $ inferExpr """
      fun(x: Int) 42
      """
  , TestCase $ assertEqual "fun var" (expected "(Int) -> Int") $ inferExpr """
      fun(x: Int) x
      """
  , TestCase $ assertEqual "const" (expected "(Int) -> (Int) -> Int") $ inferExpr """
      fun(x: Int) fun(y: Int) x
      """
  , TestCase $ assertEqual "app" (expected "Int") $ inferExpr """
      (fun(x: Int) x)(42)
      """
  , TestCase $ inferProg """
      fun id<a>(x: a): a = x
      fun test(): Int = id<Int>(42)
      """
  , TestCase $ inferProg """
      data Unit = Unit
      data File = File
      fun id<a <: Any'local>(x: a): a = x
      fun test(x: File'local): Unit = 
        let x: File'local = id<File'local>(x) in
        Unit()
      """
  , TestCase $ inferProg """
      data Unit = Unit
      data File = File
      fun f[l](file: File'l): ()'l -> File'l = fun() file
      let x = f[free](File())
      """
  ]

testData :: Test
testData = TestList
  [ TestCase $ inferProg """
      data Repository = Repository[l1, l2](File'l1, File'l2)
      fun makeRepository[lf1, lf2](file1: File'lf1, file2: File'lf2): Repository'lf1+lf2 =
        Repository[lf1, lf2](file1, file2)
      """
  , TestCase $ inferProg """
      data Repository = Repository[l1, l2](File'l1, File'l2)
      fun fst[l](repo: Repository'l): File'l =
        match repo { case Repository(file1, file2) -> file1 }
      """
  , TestCase $ inferProg """
      data Unit = Unit
      data D = D[l]((File'l) -> Unit)
      fun test[ll](d: D'll): (File'free) -> Unit =
        match d { case D(f) -> f }
      """
  ]
