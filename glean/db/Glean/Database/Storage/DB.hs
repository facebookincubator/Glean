{-
  Copyright (c) Meta Platforms, Inc. and affiliates.
  All rights reserved.

  This source code is licensed under the BSD-style license found in the
  LICENSE file in the root directory of this source tree.
-}

-- | Generic DB operations shared by the RocksDB and LMDB backends
module Glean.Database.Storage.DB (
    DB(..), Container(..), withContainer, checkpoint
  ) where

import Control.Exception (bracketOnError, mask_)
import Control.Monad
import Data.ByteString (ByteString)
import Data.Int
import qualified Data.HashMap.Strict as HashMap
import Data.List (unzip4)
import qualified Data.Vector.Storable as VS
import Data.Word
import Foreign.C.String
import Foreign.C.Types
import Foreign.ForeignPtr
import Foreign.Marshal.Alloc (free)
import Foreign.Marshal.Array
import Foreign.Ptr
import Foreign.Storable
import System.Directory
import System.FilePath

import Thrift.Protocol (fromThriftEnum, toThriftEnum)
import Util.FFI

import Glean.Database.Backup.Backend (Data(Data))
import Glean.Database.Storage
import Glean.FFI
import Glean.Repo.Text
import Glean.RTS.Foreign.FactSet (FactSet)
import Glean.RTS.Foreign.Lookup
  (CanLookup(..), Lookup(..))
import Glean.RTS.Foreign.Ownership as Ownership
import Glean.RTS.Foreign.Stats (marshalPredicateStats)
import Glean.RTS.Types (Fid(..), Pid(..))
import Glean.Types (Repo)
import qualified Glean.Types as Thrift

data DB = DB
  { dbPtr :: ForeignPtr DB
  , dbRepo :: Repo
  }

instance CanLookup DB where
  lookupName db = "rocksdb:" <> repoToText (dbRepo db)
  withLookup db f = unsafeWithForeignPtr (dbPtr db) $
    f . glean_rocksdb_database_lookup

instance DatabaseOps DB where
  close db = withContainer db glean_rocksdb_container_close

  predicateStats db = unsafeWithForeignPtr (dbPtr db)
    $ marshalPredicateStats . glean_rocksdb_database_predicateStats

  store db key value =
    withContainer db $ \s_ptr ->
    unsafeWithBytes key $ \key_ptr key_size ->
    unsafeWithBytes value $ \value_ptr value_size ->
    invoke $ glean_rocksdb_container_write_data
      s_ptr
      key_ptr
      key_size
      value_ptr
      value_size

  retrieve db key =
    withContainer db $ \s_ptr ->
    unsafeWithBytes key $ \key_ptr key_size -> do
      (value_ptr, value_size, found)
        <- invoke $ glean_rocksdb_container_read_data s_ptr key_ptr key_size
      if found /= 0
        then Just <$> unsafeMallocedByteString value_ptr value_size
        else return Nothing

  addBatchDescriptor db descriptor =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
    withUTF8Text (Thrift.batchDescriptor_location descriptor)
    $ \loc_ptr loc_size ->
    invoke $
      glean_rocksdb_add_batch_descriptor
        db_ptr
        loc_ptr
        loc_size
        (fromIntegral $ fromThriftEnum $
          Thrift.batchDescriptor_format descriptor)

  markBatchDescriptorAsWritten db location =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
    withUTF8Text location $ \loc_ptr loc_size ->
    invoke $
      glean_rocksdb_mark_batch_descriptor_as_written db_ptr loc_ptr loc_size

  isBatchDescriptorStored db location =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
    withUTF8Text location $ \loc_ptr loc_size -> do
      found <- invoke $
        glean_rocksdb_is_batch_descriptor_stored db_ptr loc_ptr loc_size
      return (found /= 0)

  getUnprocessedBatchDescriptors db =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr -> do
      (count, locs, loc_sizes, formats) <-
        invoke $ glean_rocksdb_get_unprocessed_batch_descriptors db_ptr
      results <- if count == 0
        then return []
        else forM [0 .. count - 1] $ \i -> do
          loc_ptr <- peekElemOff locs (fromIntegral i)
          loc_size <- peekElemOff loc_sizes (fromIntegral i)
          location <- unsafeMallocedUTF8 (castPtr loc_ptr) loc_size
          format <- fromIntegral <$> peekElemOff formats (fromIntegral i)
          return $ Thrift.BatchDescriptor
            { Thrift.batchDescriptor_location = location
            , Thrift.batchDescriptor_format = toThriftEnum format
            }
      free locs
      free loc_sizes
      free formats
      return results

  commit db facts = unsafeWithForeignPtr (dbPtr db) $ \db_ptr -> do
    with facts $ \facts_ptr -> invoke $ glean_rocksdb_commit db_ptr facts_ptr

  addOwnership db _ owned =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
    when (not $ HashMap.null owned) $
      withMany entry (HashMap.toList owned) $ \xs ->
      let (unit_ptrs, unit_sizes, facts_ptrs, facts_sizes) = unzip4 xs
      in
      withArray unit_ptrs $ \p_unit_ptrs ->
      withArray unit_sizes $ \p_unit_sizes ->
      withArray facts_ptrs $ \p_facts_ptrs ->
      withArray facts_sizes $ \p_facts_sizes ->
      invoke $ glean_rocksdb_add_ownership
        db_ptr
        (fromIntegral $ HashMap.size owned)
        p_unit_ptrs
        p_unit_sizes
        p_facts_ptrs
        p_facts_sizes
    where
      entry (unit, facts) f =
        unsafeWithBytes unit $ \unit_ptr unit_size ->
        VS.unsafeWith facts $ \facts_ptr ->
        f (unit_ptr, unit_size, facts_ptr, fromIntegral $ VS.length facts)

  registerACLUnits db _ names =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
    withNameArrays names $ \count p_name_ptrs p_name_sizes -> do
      first <- invoke $ glean_rocksdb_register_units
        db_ptr
        count
        p_name_ptrs
        p_name_sizes
      return (UnitId first)

  optimize db compact = withContainer db $ \s_ptr ->
    invoke $ glean_rocksdb_container_optimize s_ptr
      (fromIntegral (fromEnum compact))

  flush db = withContainer db $ \s_ptr ->
    invoke $ glean_rocksdb_container_flush s_ptr

  computeOwnership db base inv =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
    using (invoke $ glean_rocksdb_get_ownership_unit_iterator db_ptr) $
    Ownership.compute inv db base

  storeOwnership db _ own =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
    with own $ \own_ptr ->
    invoke $ glean_rocksdb_store_ownership db_ptr own_ptr

  getOwnership db = fmap Just $
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
    construct $ invoke $ glean_rocksdb_get_ownership db_ptr

  storeAccessibilityUnits db _ (UnitId first) names =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
    withNameArrays names $ \count p_name_ptrs p_name_sizes ->
      invoke $ glean_rocksdb_store_accessibility_units
        db_ptr
        first
        count
        p_name_ptrs
        p_name_sizes

  getAccessibilityOwnership db = mask_ $
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr -> do
      ptr <- invoke $ glean_rocksdb_get_accessibility_ownership db_ptr
      if ptr == nullPtr
        then return Nothing
        else Just <$> construct (return ptr)

  getUnitId db unit =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
    unsafeWithBytes unit $ \unit_ptr unit_size -> do
      w64 <- invoke $ glean_rocksdb_get_unit_id db_ptr unit_ptr unit_size
      if w64 > 0xffffffff
        then return Nothing
        else return (Just (UnitId (fromIntegral w64)))

  getUnit db unit =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr -> do
      (unit_ptr, unit_size) <- invoke $ glean_rocksdb_get_unit db_ptr unit
      if unit_size /= 0
        then Just <$> unsafeMallocedByteString unit_ptr unit_size
        else return Nothing

  getUnitsByPrefix db prefix =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
    unsafeWithBytes prefix $ \prefix_ptr prefix_size -> do
      (count, names, name_sizes, ids) <-
        invoke $ glean_rocksdb_get_units_by_prefix
          db_ptr prefix_ptr prefix_size
      -- glean_rocksdb_get_units_by_prefix always mallocs the three arrays
      -- (even when count == 0) and hands ownership to us, so we must always
      -- free them — not just on the non-empty path.
      results <-
        if count == 0
          then return []
          else forM [0 .. count - 1] $ \i -> do
            name_ptr <- peekElemOff names (fromIntegral i)
            name_size <- peekElemOff name_sizes
              (fromIntegral i)
            name <- unsafeMallocedByteString
              name_ptr name_size
            uid <- peekElemOff ids (fromIntegral i)
            return (name, UnitId uid)
      free names
      free name_sizes
      free ids
      return results

  addDefineOwnership db _ define =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
    with define $ \define_ptr ->
      invoke $ glean_rocksdb_add_define_ownership db_ptr define_ptr

  computeDerivedOwnership db _ ownership base (Pid pid) =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
    using
      (invoke $
        glean_rocksdb_get_derived_fact_ownership_iterator
          db_ptr
          (fromIntegral pid)) $
      Ownership.computeDerivedOwnership ownership base

  cacheOwnership db =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
      invoke $ glean_rocksdb_cache_ownership db_ptr

  prepareFactOwnerCache db =
    unsafeWithForeignPtr (dbPtr db) $ \db_ptr ->
      invoke $ glean_rocksdb_prepare_fact_owner_cache db_ptr

  backup db _ scratch process = do
    let path = scratch </> "backup"
    createDirectoryIfMissing True path
    withContainer db $ \s_ptr ->
      withCString path $ invoke . glean_rocksdb_container_backup s_ptr
    process path (Data 0)

-- | Create an openable snapshot (a RocksDB Checkpoint) of the DB under
-- @scratch/db@ and hand the resulting directory to @process@. Unlike
-- 'backup' (a BackupEngine backup), the snapshot directory is itself a valid
-- DB, so a restore can rename it into place without a second full copy.
--
-- The target directory must not already exist (RocksDB CreateCheckpoint
-- requires this and stages via a sibling @db.tmp@ that it renames on
-- success), so we do not pre-create it. An absolute path is passed to the
-- FFI as RocksDB requires.
checkpoint :: DB -> FilePath -> (FilePath -> Data -> IO a) -> IO a
checkpoint db scratch process = do
  let path = scratch </> "db"
  absPath <- makeAbsolute path
  -- The checkpoint is a real directory (not a temp file), so clean it up if a
  -- later step fails. bracketOnError masks the window between creating the
  -- snapshot and handing it to the continuation, so an async exception there
  -- still triggers cleanup. The enclosing scratch dir is also cleaned by the
  -- caller; this just avoids leaving an orphaned snapshot mid-operation.
  bracketOnError
    (withContainer db $ \s_ptr ->
      withCString absPath $ invoke . glean_rocksdb_container_checkpoint s_ptr)
    (\_ -> removePathForcibly path)
    (\_ -> process path (Data 0))

newtype Container = Container (Ptr Container)
  deriving(Storable)

instance Static Container where
  destroyStatic = glean_rocksdb_container_free

-- | Pass the names to a foreign function as their number, an array of
-- pointers to them and an array of their sizes, valid during the call.
withNameArrays
  :: [ByteString] -> (CSize -> Ptr (Ptr ()) -> Ptr CSize -> IO a) -> IO a
withNameArrays names f =
  withMany (\name g -> unsafeWithBytes name (curry g)) names $ \entries ->
  let (ptrs, sizes) = unzip entries in
  withArray ptrs $ \p_ptrs ->
  withArray sizes $ \p_sizes ->
  f (fromIntegral $ length names) p_ptrs p_sizes

withContainer :: DB -> (Container -> IO a) -> IO a
withContainer db f = unsafeWithForeignPtr (dbPtr db) $
  f . glean_rocksdb_database_container

foreign import ccall safe glean_rocksdb_container_free
  :: Container -> IO ()

foreign import ccall safe glean_rocksdb_container_close
  :: Container -> IO ()

foreign import ccall safe glean_rocksdb_container_backup
  :: Container -> CString -> IO CString

foreign import ccall safe glean_rocksdb_container_checkpoint
  :: Container -> CString -> IO CString

foreign import ccall unsafe glean_rocksdb_container_write_data
  :: Container
  -> Ptr ()
  -> CSize
  -> Ptr ()
  -> CSize
  -> IO CString

foreign import ccall unsafe glean_rocksdb_container_read_data
  :: Container
  -> Ptr ()
  -> CSize
  -> Ptr (Ptr ())
  -> Ptr CSize
  -> Ptr CChar
  -> IO CString

foreign import ccall safe glean_rocksdb_add_batch_descriptor
  :: Ptr DB
  -> Ptr ()
  -> CSize
  -> CInt
  -> IO CString

foreign import ccall safe glean_rocksdb_mark_batch_descriptor_as_written
  :: Ptr DB
  -> Ptr ()
  -> CSize
  -> IO CString

foreign import ccall safe glean_rocksdb_is_batch_descriptor_stored
  :: Ptr DB
  -> Ptr ()
  -> CSize
  -> Ptr CChar
  -> IO CString

foreign import ccall safe glean_rocksdb_get_unprocessed_batch_descriptors
  :: Ptr DB
  -> Ptr CSize
  -> Ptr (Ptr CString)
  -> Ptr (Ptr CSize)
  -> Ptr (Ptr Word32)
  -> IO CString

foreign import ccall safe glean_rocksdb_container_optimize
  :: Container -> CBool -> IO CString

foreign import ccall safe glean_rocksdb_container_flush
  :: Container -> IO CString

foreign import ccall unsafe glean_rocksdb_database_container
  :: Ptr DB -> Container

foreign import ccall unsafe glean_rocksdb_database_lookup
  :: Ptr DB -> Ptr Lookup

foreign import ccall safe glean_rocksdb_commit
  :: Ptr DB
  -> Ptr FactSet
  -> IO CString

foreign import ccall safe glean_rocksdb_add_ownership
  :: Ptr DB
  -> CSize
  -> Ptr (Ptr ())
  -> Ptr CSize
  -> Ptr (Ptr Fid)
  -> Ptr CSize
  -> IO CString

foreign import ccall safe glean_rocksdb_register_units
  :: Ptr DB
  -> CSize
  -> Ptr (Ptr ())
  -> Ptr CSize
  -> Ptr Word32
  -> IO CString

foreign import ccall safe glean_rocksdb_get_ownership_unit_iterator
  :: Ptr DB
  -> Ptr Ownership.UnitIterator
  -> IO CString

foreign import ccall unsafe glean_rocksdb_database_predicateStats
  :: Ptr DB
  -> Ptr CSize
  -> Ptr (Ptr Int64)
  -> Ptr (Ptr Word64)
  -> Ptr (Ptr Word64)
  -> IO CString

foreign import ccall unsafe glean_rocksdb_get_unit_id
  :: Ptr DB
  -> Ptr ()
  -> CSize
  -> Ptr Word64
  -> IO CString

foreign import ccall unsafe glean_rocksdb_get_unit
  :: Ptr DB
  -> UnitId
  -> Ptr (Ptr ())
  -> Ptr CSize
  -> IO CString

foreign import ccall safe glean_rocksdb_get_units_by_prefix
  :: Ptr DB
  -> Ptr ()
  -> CSize
  -> Ptr CSize
  -> Ptr (Ptr (Ptr ()))
  -> Ptr (Ptr CSize)
  -> Ptr (Ptr Word32)
  -> IO CString

foreign import ccall safe glean_rocksdb_store_ownership
  :: Ptr DB
  -> Ptr ComputedOwnership
  -> IO CString

foreign import ccall unsafe glean_rocksdb_get_ownership
  :: Ptr DB
  -> Ptr (Ptr Ownership)
  -> IO CString

foreign import ccall safe glean_rocksdb_add_define_ownership
  :: Ptr DB
  -> Ptr DefineOwnership
  -> IO CString

foreign import ccall safe glean_rocksdb_store_accessibility_units
  :: Ptr DB
  -> Word32
  -> CSize
  -> Ptr (Ptr ())
  -> Ptr CSize
  -> IO CString

foreign import ccall unsafe glean_rocksdb_get_accessibility_ownership
  :: Ptr DB
  -> Ptr (Ptr Ownership)
  -> IO CString

foreign import ccall unsafe glean_rocksdb_get_derived_fact_ownership_iterator
  :: Ptr DB
  -> Word64
  -> Ptr Ownership.DerivedFactOwnershipIterator
  -> IO CString

foreign import ccall unsafe glean_rocksdb_cache_ownership
  :: Ptr DB
  -> IO CString

foreign import ccall safe glean_rocksdb_prepare_fact_owner_cache
  :: Ptr DB
  -> IO CString
