{-# LANGUAGE OverloadedStrings #-}

module Aoc.Store
  ( Store
  , openStore
  , closeStore
  , page
  , putPage
  , officialInput
  , putOfficialInput
  , sessionId
  , setSessionId
  , lastRequestAt
  , setLastRequestAt
  , retryAt
  , setRetryAt
  , clearRetryAt
  ) where

import Data.Char (isHexDigit)
import Data.Text (Text)
import qualified Data.Text as Text
import Database.SQLite.Simple

-- The tables match the existing advent.db. Opening the file does not drop the other tables.
data Store = Store Connection

openStore :: FilePath -> IO Store
openStore path = do
  conn <- open path
  execute_ conn "PRAGMA foreign_keys = ON"
  execute_ conn "PRAGMA busy_timeout = 5000"
  if path == ":memory:"
    then pure ()
    else execute_ conn "PRAGMA journal_mode = WAL"
  mapM_ (execute_ conn) schema
  pure (Store conn)

closeStore :: Store -> IO ()
closeStore (Store conn) = close conn

page :: Store -> Int -> Int -> Int -> IO (Maybe Text)
page (Store conn) year day part = do
  rows <- query conn
    "SELECT text FROM pages WHERE year = ? AND day = ? AND part = ?"
    (year, day, part) :: IO [Only Text]
  pure (case rows of
    Only text : _ -> Just text
    [] -> Nothing)

putPage :: Store -> Int -> Int -> Int -> Text -> Text -> IO ()
putPage (Store conn) year day part text fetchedAt =
  execute conn
    "INSERT INTO pages (year, day, part, text, fetched_at) VALUES (?, ?, ?, ?, ?) \
    \ON CONFLICT (year, day, part) DO UPDATE SET text = excluded.text, fetched_at = excluded.fetched_at"
    (year, day, part, text, fetchedAt)

officialInput :: Store -> Int -> Int -> IO (Maybe Text)
officialInput (Store conn) year day = do
  rows <- query conn
    "SELECT body FROM inputs WHERE year = ? AND day = ? AND kind = 'official' AND name = ''"
    (year, day) :: IO [Only Text]
  pure (case rows of
    Only body : _ -> Just body
    [] -> Nothing)

putOfficialInput :: Store -> Int -> Int -> Text -> IO ()
putOfficialInput (Store conn) year day body =
  execute conn
    "INSERT INTO inputs (year, day, kind, name, body) VALUES (?, ?, 'official', '', ?) \
    \ON CONFLICT (year, day, kind, name) DO UPDATE SET body = excluded.body"
    (year, day, body)

sessionId :: Store -> IO (Maybe String)
sessionId (Store conn) = do
  rows <- query_ conn "SELECT session_id FROM session WHERE id = 1" :: IO [Only Text]
  pure (case rows of
    Only value : _ -> Just (Text.unpack value)
    [] -> Nothing)

setSessionId :: Store -> String -> IO (Either String ())
setSessionId (Store conn) raw =
  let value = Text.strip (Text.pack raw)
  in if Text.null value || not (Text.all isHexDigit value)
    then pure (Left "session id must be the hex value of the session cookie")
    else do
      execute conn
        "INSERT INTO session (id, session_id) VALUES (1, ?) \
        \ON CONFLICT (id) DO UPDATE SET session_id = excluded.session_id"
        (Only value)
      pure (Right ())

lastRequestAt :: Store -> IO (Maybe String)
lastRequestAt (Store conn) = oneText "SELECT at FROM last_request WHERE id = 1" conn

setLastRequestAt :: Store -> String -> IO ()
setLastRequestAt (Store conn) at =
  execute conn
    "INSERT INTO last_request (id, at) VALUES (1, ?) ON CONFLICT (id) DO UPDATE SET at = excluded.at"
    (Only (Text.pack at))

retryAt :: Store -> IO (Maybe String)
retryAt (Store conn) = oneText "SELECT retry_at FROM server_wait WHERE id = 1" conn

setRetryAt :: Store -> String -> IO ()
setRetryAt (Store conn) at =
  execute conn
    "INSERT INTO server_wait (id, retry_at) VALUES (1, ?) \
    \ON CONFLICT (id) DO UPDATE SET retry_at = excluded.retry_at"
    (Only (Text.pack at))

clearRetryAt :: Store -> IO ()
clearRetryAt (Store conn) = execute_ conn "DELETE FROM server_wait WHERE id = 1"

oneText :: Query -> Connection -> IO (Maybe String)
oneText sql conn = do
  rows <- query_ conn sql :: IO [Only Text]
  pure (case rows of
    Only value : _ -> Just (Text.unpack value)
    [] -> Nothing)

schema :: [Query]
schema =
  [ "CREATE TABLE IF NOT EXISTS pages (\
    \ year INTEGER NOT NULL,\
    \ day INTEGER NOT NULL,\
    \ part INTEGER NOT NULL CHECK (part IN (1, 2)),\
    \ text TEXT NOT NULL,\
    \ fetched_at TEXT NOT NULL,\
    \ PRIMARY KEY (year, day, part)\
    \) STRICT"
  , "CREATE TABLE IF NOT EXISTS inputs (\
    \ year INTEGER NOT NULL,\
    \ day INTEGER NOT NULL,\
    \ kind TEXT NOT NULL CHECK (kind IN ('official', 'scratch')),\
    \ name TEXT NOT NULL DEFAULT '',\
    \ body TEXT NOT NULL,\
    \ PRIMARY KEY (year, day, kind, name),\
    \ CHECK ((kind = 'official' AND name = '') OR (kind = 'scratch' AND length(name) > 0))\
    \) STRICT"
  , "CREATE TABLE IF NOT EXISTS last_request (\
    \ id INTEGER PRIMARY KEY CHECK (id = 1),\
    \ at TEXT NOT NULL\
    \) STRICT"
  , "CREATE TABLE IF NOT EXISTS server_wait (\
    \ id INTEGER PRIMARY KEY CHECK (id = 1),\
    \ retry_at TEXT NOT NULL\
    \) STRICT"
  , "CREATE TABLE IF NOT EXISTS session (\
    \ id INTEGER PRIMARY KEY CHECK (id = 1),\
    \ session_id TEXT NOT NULL CHECK (length(session_id) > 0)\
    \) STRICT"
  ]
