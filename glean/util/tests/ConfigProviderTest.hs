{-
  Copyright (c) Meta Platforms, Inc. and affiliates.
  All rights reserved.

  This source code is licensed under the BSD-style license found in the
  LICENSE file in the root directory of this source tree.
-}

module ConfigProviderTest (main) where

import Control.Concurrent
import Data.ByteString (ByteString)
import Data.IORef

import Test.HUnit
import TestRunner

import Glean.Init
import Glean.Impl.TestConfigProvider
import Glean.Util.ConfigProvider

testConfigProvider :: Test
testConfigProvider = TestCase $
  withConfigProvider defaultConfigOptions $ \(cfg :: TestConfigAPI) -> do
    setTestConfig cfg "a" "b"
    result <- get cfg "a" Right
    assertEqual "get" "b" result

    ref <- newIORef []
    done <- newEmptyMVar
    let fn contents = modifyIORef ref (contents:) >> putMVar done ()
    _ <- subscribe cfg "a" fn Right
    takeMVar done
    result <- readIORef ref
    assertEqual "subscribe" ["b"] result

    setTestConfig cfg "a" "c"
    takeMVar done
    result <- readIORef ref
    assertEqual "subscribe" ["c","b"] result

-- | After a quick series of writes, the subscriber must end up with the
-- contents of the last write.
testLastWriteWins :: Test
testLastWriteWins = TestCase $
  withConfigProvider defaultConfigOptions $ \(cfg :: TestConfigAPI) -> do
    setTestConfig cfg "a" "0"
    ref <- newIORef ""
    _ <- subscribe cfg "a" (writeIORef ref) Right
    mapM_ (setTestConfig cfg "a") ["1", "2", "3"]
    result <- waitForValue ref "3"
    assertEqual "last write" "3" result

-- | A subscriber whose update fails must not stop the other subscribers to
-- the same config from getting the update.
testFailingSubscriber :: Test
testFailingSubscriber = TestCase $
  withConfigProvider defaultConfigOptions $ \(cfg :: TestConfigAPI) -> do
    setTestConfig cfg "a" "good"
    ref <- newIORef ""
    let
      rejectBad contents
        | contents == "bad" = Left "bad config"
        | otherwise = Right contents
      subscribeFailing =
        subscribe cfg "a" (\(_ :: ByteString) -> return ()) rejectBad
    -- A failing subscriber on each side, so that one of them runs first
    -- whatever order the callbacks run in.
    _ <- subscribeFailing
    _ <- subscribe cfg "a" (writeIORef ref) Right
    _ <- subscribeFailing
    setTestConfig cfg "a" "bad"
    result <- waitForValue ref "bad"
    assertEqual "update after a failing subscriber" "bad" result

-- | Waits up to 30s for the subscriber to see the expected contents, because
-- updates are delivered asynchronously. Returns the last contents seen.
waitForValue :: IORef ByteString -> ByteString -> IO ByteString
waitForValue ref expected = go (3000 :: Int)
  where
    go n = do
      result <- readIORef ref
      if result == expected || n == 0
        then return result
        else threadDelay 10000 >> go (n - 1)

main :: IO ()
main = withUnitTest $ testRunner $ TestList
  [ TestLabel "TestConfigProvider" testConfigProvider
  , TestLabel "LastWriteWins" testLastWriteWins
  , TestLabel "FailingSubscriber" testFailingSubscriber
  ]
