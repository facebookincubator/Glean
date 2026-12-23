{-
  Copyright (c) Meta Platforms, Inc. and affiliates.
  All rights reserved.

  This source code is licensed under the BSD-style license found in the
  LICENSE file in the root directory of this source tree.
-}

-- | An implementation of ConfigProvider that uses files on the local
-- filesystem, watching for changes using fsnotify.

{-# LANGUAGE ApplicativeDo, CPP #-}
module Glean.Impl.ConfigProvider (
    LocalConfigOptions(..),
    LocalSubscription,
    ConfigAPI(..),
  ) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import qualified Data.ByteString as ByteString
import Data.ByteString (ByteString)
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Options.Applicative
import System.Directory
import System.FilePath
import System.IO.Error
import qualified System.FSNotify as FSNotify

import Util.Concurrent
import Util.Control.Exception
import Util.Log

import Glean.Util.ConfigProvider

data ConfigAPI = ConfigAPI
  { opts :: LocalConfigOptions
  , subscriptions :: MVar (HashMap FilePath [ByteString -> IO ()])
      -- ^ The callbacks for each subscribed file, keyed by the file's path
      -- under the canonicalized config directory, which is the path that
      -- fsnotify reports.
  , startWatching :: IO FilePath
      -- ^ Starts watching the config directory the first time it runs, and
      -- returns the canonicalized config directory. Watching waits for the
      -- first subscription because the directory might not exist before
      -- then, and a directory that does not exist cannot be watched.
  }

newtype LocalConfigOptions = LocalConfigOptions
  { configDir :: Maybe FilePath
      -- ^ directory where the configs are found. If Nothing, we'll
      -- use $HOME/.config/glean.
  }

type instance ConfigOptions ConfigAPI = LocalConfigOptions

data LocalSubscription a = LocalSubscription

newtype ConfigProviderException = ConfigProviderException Text
  deriving (Show)

instance Exception ConfigProviderException

instance ConfigProvider ConfigAPI where
  configOptions = do
    configDir <- optional $ strOption
      (  long "config-dir"
      <> metavar "DIR"
      <> help ("directory where the config files can be found " <>
        "(default: $HOME/.config/glean)")
      )
    return LocalConfigOptions{..}

  defaultConfigOptions = LocalConfigOptions { configDir = Nothing }

  withConfigProvider opts f =
    FSNotify.withManagerConf watchConfig $ \manager -> do
      subscriptions <- newMVar HashMap.empty
      -- fsnotify 0.3 runs the handler for each event in its own thread, so
      -- this lock makes updates reach the callbacks one at a time.
      updating <- newMVar ()
      startWatching <- cacheSuccess $ do
        dir <- canonicalizePath =<< getDir opts
        _ <- FSNotify.watchTree manager dir isUpdate $ \event ->
          withMVar updating $ \() ->
            deliver subscriptions (FSNotify.eventPath event)
        return dir
      f ConfigAPI{..}

  type Subscription ConfigAPI = LocalSubscription

  subscribe cfg@ConfigAPI{..} path updated deserializer = do
    a <- get cfg path deserializer
    updated a
    dir <- startWatching
    let
      changed contents =
        deserialize path deserializer contents >>= updated
    modifyMVar_ subscriptions $
      return . HashMap.insertWith (++) (dir </> Text.unpack path) [changed]
    return LocalSubscription

  cancel _ _ = return () -- unimplemented for now

  get ConfigAPI{..} path deserializer = do
    dir <- getDir opts
    contents <- ByteString.readFile (dir </> Text.unpack path)
      `catch` \e ->
        if isDoesNotExistError e
          then throwIO $ ConfigProviderException $
            "no config for " <> path <> " at " <>
              Text.pack (dir </> Text.unpack path)
          else
            throwIO e
    deserialize path deserializer contents

  isConfigFailure _ e
    | Just ConfigProviderException{} <- fromException e = True
    | otherwise = False

-- | fsnotify 0.3 drops an event for a path that arrives within 1ms of the
-- previous one. Rewriting a file can produce two such events, one when the
-- file is truncated and one when it is written, so the event for the new
-- contents could be dropped. fsnotify 0.4 does not drop events.
watchConfig :: FSNotify.WatchConfig
#if MIN_VERSION_fsnotify(0,4,0)
watchConfig = FSNotify.defaultConfig
#else
watchConfig =
  FSNotify.defaultConfig { FSNotify.confDebounce = FSNotify.NoDebounce }
#endif

-- | Whether an event can mean that a file has new contents. The event
-- constructors differ between fsnotify 0.3, which internal builds use, and
-- fsnotify 0.4, which open-source builds use.
isUpdate :: FSNotify.Event -> Bool
isUpdate event = case event of
  -- A file was created or moved into place.
  FSNotify.Added{} -> True
  -- A file was written.
  FSNotify.Modified{} -> True
  FSNotify.Removed{} -> False
  FSNotify.Unknown{} -> False
#if MIN_VERSION_fsnotify(0,4,0)
  -- Modified already reports the write, so accepting this as well would
  -- deliver each write twice.
  FSNotify.CloseWrite{} -> False
  FSNotify.ModifiedAttributes{} -> False
  FSNotify.WatchedDirectoryRemoved{} -> False
#endif

-- | Passes the contents of a changed file to its callbacks. A path without
-- callbacks, such as a directory, is ignored. A failure is logged and does
-- not stop the remaining callbacks: an exception that escapes the handler
-- stops fsnotify 0.3 from delivering any further events. A reader can see a
-- partly written file, which might fail to deserialize; the event for the
-- rest of the write delivers the complete contents.
deliver :: MVar (HashMap FilePath [ByteString -> IO ()]) -> FilePath -> IO ()
deliver subscriptions file = do
  callbacks <- fromMaybe [] . HashMap.lookup file <$> readMVar subscriptions
  unless (null callbacks) $ do
    result <- tryAll (ByteString.readFile file)
    case result of
      Left e -> logWarning $ "Cannot read config " <> file <> ": " <> show e
      Right contents -> forM_ callbacks $ \callback ->
        callback contents `catchAll` \e ->
          logWarning $ "Config update failed for " <> file <> ": " <> show e

deserialize :: ConfigPath -> Deserializer a -> ByteString -> IO a
deserialize path deserializer contents =
  case deserializer contents of
    Left err -> throwIO $ ConfigProviderException $
      "deserialization failed for: " <> path <>
      ": " <> Text.pack err
    Right a -> return a

-- | default to $HOME/.config/glean if --config-dir is not set
getDir :: LocalConfigOptions -> IO FilePath
getDir opts =
  case configDir opts of
    Nothing -> getXdgDirectory XdgConfig "glean"
    Just dir -> return dir
