{-
  Copyright (c) Meta Platforms, Inc. and affiliates.
  All rights reserved.

  This source code is licensed under the BSD-style license found in the
  LICENSE file in the root directory of this source tree.
-}

{-

Generic indexer for SCIP, "semantic code intelligence protocol":
a typed lsif-like indexer format from SourceGraph.

See https://github.com/sourcegraph/scip

-}

module Glean.SCIP.Driver (

    ScipIndexerParams(..),
    runIndexer,
    resolveScipToGlean,
    runRustIndexer,

  ) where

import Data.Maybe ( fromMaybe )
import Control.Monad
import System.Directory
import System.FilePath ( (</>), takeBaseName )
import System.IO.Temp ( withSystemTempDirectory )
import System.Process ( callProcess )
import Text.Printf ( printf )
import Util.Log ( logInfo )
import qualified Data.Aeson as Aeson

data ScipIndexerParams = ScipIndexerParams
  { scipBinary :: FilePath
  , scipArgs :: FilePath -> [String]
  , scipOutDir :: Maybe FilePath
  , scipRoot :: FilePath
  , scipWritesLocal :: Bool
     -- ^ e.g. rust-analyzer always writes index.scip to repoDir
  , scipToGlean :: Maybe FilePath
     -- ^ explicit path to scip-to-glean binary override
  }

-- | Run a generic SCIP-producing indexer, and convert to a
-- Glean's scip.angle database returning a single JSON value
-- that can be sent to the Glean server
runIndexer :: ScipIndexerParams -> IO Aeson.Value
runIndexer params@ScipIndexerParams{..} = do
  repoDir <- makeAbsolute scipRoot
  withDirOrTmp scipOutDir $ \scipDir -> do
    let scipFile = scipDir </> "index.scip"
    runSCIPIndexer params { scipRoot = repoDir } scipFile
    when scipWritesLocal $ do
        copyFile (repoDir </> "index.scip") scipFile
        removeFile (repoDir </> "index.scip")
    bin <- resolveScipToGlean scipToGlean
    runRustIndexer bin scipFile scipDir (Just repoDir)

withDirOrTmp :: Maybe FilePath -> (FilePath -> IO a) -> IO a
withDirOrTmp Nothing f = withSystemTempDirectory "glean-scip" f
withDirOrTmp (Just dir) f = withCurrentDirectory dir $ f dir

-- | Run a SCIP indexer on a repository, put scip dump output
-- into outputFile
runSCIPIndexer :: ScipIndexerParams -> FilePath -> IO ()
runSCIPIndexer ScipIndexerParams{..} outputFile =
  withCurrentDirectory scipRoot $ do
    logInfo $
      printf "Indexing %s with %s" (takeBaseName scipRoot) scipBinary
    let args = scipArgs outputFile
    logInfo $
      printf "Running command: %s %s" scipBinary (unwords args)
    callProcess scipBinary args

-- | Resolve which scip-to-glean binary to use.
-- If an explicit path is given, use it. Otherwise look for
-- @scip-to-glean@ on PATH.
resolveScipToGlean :: Maybe FilePath -> IO FilePath
resolveScipToGlean (Just path) = return path
resolveScipToGlean Nothing = do
  mBin <- findExecutable "scip-to-glean"
  case mBin of
    Just bin -> do
      logInfo $ "Found scip-to-glean on PATH: " <> bin
      return bin
    Nothing ->
      error "scip-to-glean not found. Please install it or \
            \pass --scip-to-glean <path>"

-- | Convert @scipFile@ to Glean facts with the scip-to-glean binary
-- @rustIndexer@, writing its JSON output under @tmpDir@, and return that
-- JSON. With @sourceRoot@, the converter also reads the source files to
-- write @src.FileLines@ facts. The output includes @scip.DefinitionRole@,
-- @scip.ReferenceRole@ and, with @--symbol-parts@, the parts of each symbol
-- (@scip.SymbolParts@ etc.), which is safe here because @glean index@
-- creates the database with its own schema.
runRustIndexer :: FilePath -> FilePath -> FilePath
  -> Maybe FilePath -> IO Aeson.Value
runRustIndexer rustIndexer scipFile tmpDir sourceRoot = do
  let jsonPath = tmpDir </> "index.json"
  logInfo $ printf "Using Rust SCIP converter: %s" rustIndexer
  let baseArgs =
        [ "--input", scipFile
        , "--infer-language"
        , "--symbol-parts"
        , "--output", jsonPath ]
      args = case sourceRoot of
        Just root -> baseArgs ++ ["--source-root", root]
        Nothing -> baseArgs
  callProcess rustIndexer args
  mJson <- Aeson.decodeFileStrict jsonPath
  return $
    fromMaybe (error "scip-to-glean: invalid JSON") mJson
