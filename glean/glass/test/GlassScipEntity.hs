{-
  Copyright (c) Meta Platforms, Inc. and affiliates.
  All rights reserved.

  This source code is licensed under the BSD-style license found in the
  LICENSE file in the root directory of this source tree.
-}

module GlassScipEntity (main) where

import Data.Either (isRight)
import Data.Text (Text)
import Test.HUnit

import TestRunner
import Glean.Init (withUnitTest)

import qualified Glean
import Glean.Glass.SymbolId (entityLanguage, entityToAngle, scipEntity)
import Glean.Glass.Types (Language(..))
import qualified Glean.Schema.Code.Types as Code
import qualified Glean.Schema.CodeScip.Types as CodeScip
import qualified Glean.Schema.Scip.Types as Scip

main :: IO ()
main = withUnitTest $ testRunner $ TestList $
  map constructorTest scipConstructors ++ [emptyTest]

some :: Scip.SomeEntity
some = Scip.SomeEntity (Glean.justId (Glean.IdOf (Glean.Fid 1)))

scipConstructors
  :: [(String, Scip.SomeEntity -> CodeScip.Entity, Language)]
scipConstructors =
  [ ("rust", CodeScip.Entity_rust, Language_Rust)
  , ("go", CodeScip.Entity_go, Language_Go)
  , ("typescript", CodeScip.Entity_typescript, Language_TypeScript)
  , ("java", CodeScip.Entity_java, Language_Java)
  , ("kotlin", CodeScip.Entity_kotlin, Language_Kotlin)
  , ("swift", CodeScip.Entity_swift, Language_Swift)
  , ("python", CodeScip.Entity_python, Language_Python)
  , ("typescriptReact", CodeScip.Entity_typescriptReact,
      Language_TypeScriptReact)
  , ("javascript", CodeScip.Entity_javascript, Language_JavaScript)
  , ("javascriptReact", CodeScip.Entity_javascriptReact,
      Language_JavaScriptReact)
  , ("c", CodeScip.Entity_c, Language_C)
  , ("cpp", CodeScip.Entity_cpp, Language_Cpp)
  , ("ruby", CodeScip.Entity_ruby, Language_Ruby)
  , ("csharp", CodeScip.Entity_csharp, Language_CSharp)
  , ("visualBasic", CodeScip.Entity_visualBasic, Language_VisualBasic)
  , ("dart", CodeScip.Entity_dart, Language_Dart)
  , ("php", CodeScip.Entity_php, Language_PHP)
  ]

constructorTest
  :: (String, Scip.SomeEntity -> CodeScip.Entity, Language) -> Test
constructorTest (name, ctor, lang) = TestLabel name $ TestCase $ do
  let e = ctor some
  assertEqual "scipEntity" (Just some) (scipEntity e)
  assertEqual "entityLanguage" lang (entityLanguage (Code.Entity_scip e))
  assertBool "entityToAngle" (isRight (entityToAngle (Code.Entity_scip e)))

emptyTest :: Test
emptyTest = TestLabel "EMPTY" $ TestCase $ do
  assertEqual "scipEntity" Nothing (scipEntity CodeScip.Entity_EMPTY)
  assertEqual "entityLanguage" (Language__UNKNOWN 0)
    (entityLanguage (Code.Entity_scip CodeScip.Entity_EMPTY))
  case entityToAngle (Code.Entity_scip CodeScip.Entity_EMPTY) of
    Left err ->
      assertEqual "error" ("toAngle: Unknown SCIP language" :: Text) err
    Right _ -> assertFailure "expected Left for Entity_EMPTY"
