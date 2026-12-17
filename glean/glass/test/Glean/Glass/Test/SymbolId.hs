{-
  Copyright (c) Meta Platforms, Inc. and affiliates.
  All rights reserved.

  This source code is licensed under the BSD-style license found in the
  LICENSE file in the root directory of this source tree.
-}

module Glean.Glass.Test.SymbolId (main) where

import qualified Data.Text as Text
import Test.HUnit (Test(..), assertBool, assertEqual)

import Glean.Glass.SymbolId (encodeSymbolIdPiece, symbolTokens)
import Glean.Glass.Types (SymbolId(..))
import Glean.Init (withUnitTest)
import TestRunner (testRunner)

main :: IO ()
main = withUnitTest $ testRunner $ TestList
  [ TestLabel "dot-segments-round-trip" $ TestCase $ do
      let pieces = ["rust-analyzer", "cargo", "sql", ".", "..", "lib/"]
          ident = Text.intercalate "/" (map encodeSymbolIdPiece pieces)
          segments = Text.splitOn "/" ident
      assertBool ("no dot segments in " <> Text.unpack ident) $
        "." `notElem` segments && ".." `notElem` segments
      case symbolTokens (SymbolId ("fbsource/rs/" <> ident)) of
        Right (_, _, decoded, _) -> assertEqual "decoded" pieces decoded
        Left err -> fail (Text.unpack err)
  ]
