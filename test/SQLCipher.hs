{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Rank2Types #-}
module SQLCipher (sqlcipherTest) where

import Database.SQLite3
import Test.HUnit
#ifdef direct_sqlite_sqlcipher
import qualified Data.Text as T
#endif

sqlcipherTest :: (forall a. (Database -> IO a) -> IO a) -> Maybe Test
#ifdef direct_sqlite_sqlcipher
sqlcipherTest withConn = Just $ TestLabel "SQLCipher" $ TestCase $ withConn $ \conn -> do
  stmt <- prepare conn "PRAGMA cipher_version"
  Row <- step stmt
  val <- column stmt 0
  finalize stmt
  case val of
    SQLText v | not (T.null v) -> return ()
    other -> assertFailure $ "Expected non-empty cipher_version, got: " ++ show other
#else
sqlcipherTest _ = Nothing
#endif
