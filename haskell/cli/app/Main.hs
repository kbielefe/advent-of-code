module Main (main) where

import Aoc.Download
  ( DownloadResult (..)
  , Target (..)
  , download
  , liveHttp
  )
import Aoc.Store (closeStore, openStore, setSessionId)
import Data.Time (UTCTime, getCurrentTime)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitWith, ExitCode (..))
import System.IO (hPutStrLn, stderr, getLine, hIsTerminalDevice, stdin)

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left usage -> do
      hPutStrLn stderr usage
      exitWith (ExitFailure 2)
    Right (dbPath, Session) -> storeSession dbPath
    Right (dbPath, Download year day part) -> do
      clock <- readClock
      store <- openStore dbPath
      pageResult <- download store liveHttp clock year day (Page part)
      inputResult <- case (part, pageResult) of
        (1, Locked _) -> pure Nothing
        (1, NotADay) -> pure Nothing
        (1, Part2NeedsPart1) -> pure Nothing
        (1, _) -> Just <$> download store liveHttp clock year day Input
        _ -> pure Nothing
      closeStore store
      mapM_ (putStrLn . line year day (Page part)) [pageResult]
      mapM_ (putStrLn . line year day Input) inputResult
      exitWith (exitCode (pageResult : maybe [] (: []) inputResult))

storeSession :: FilePath -> IO ()
storeSession dbPath = do
  interactive <- hIsTerminalDevice stdin
  if interactive
    then hPutStrLn stderr "Paste the session cookie value, then press enter."
    else pure ()
  raw <- getLine
  store <- openStore dbPath
  result <- setSessionId store raw
  closeStore store
  case result of
    Left message -> do
      hPutStrLn stderr message
      exitWith (ExitFailure 2)
    Right () -> putStrLn "Session stored."

readClock :: IO (IO UTCTime)
readClock = do
  env <- lookupEnv "AOC_NOW"
  pure $ case env of
    Nothing -> getCurrentTime
    Just "" -> getCurrentTime
    Just text -> case parseIso text of
      Just instant -> pure instant
      Nothing -> fail "AOC_NOW is not an ISO time"

parseIso :: String -> Maybe UTCTime
parseIso text = parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" text

data Command = Download Int Int Int | Session

parseArgs :: [String] -> Either String (FilePath, Command)
parseArgs = go "advent.db"
  where
    go _ ("--db" : path : rest) = go path rest
    go db ["session"] = Right (db, Session)
    go db ["download", yearText, dayText] = downloadCommand db yearText dayText 1
    go db ["download", yearText, dayText, "--part", partText] = case partText of
      "1" -> downloadCommand db yearText dayText 1
      "2" -> downloadCommand db yearText dayText 2
      _ -> Left usage
    go _ _ = Left usage

downloadCommand :: FilePath -> String -> String -> Int -> Either String (FilePath, Command)
downloadCommand db yearText dayText part = case (readNatural yearText, readNatural dayText) of
  (Just year, Just day) -> Right (db, Download year day part)
  _ -> Left usage

readNatural :: String -> Maybe Int
readNatural text = case text of
  digit : _ | all (`elem` ['0' .. '9']) text && digit /= '0' -> Just (read text)
  _ -> Nothing

usage :: String
usage =
  unlines
    [ "usage: aoc [--db PATH] download YEAR DAY [--part 1|2]"
    , "       aoc [--db PATH] session"
    ]

line :: Int -> Int -> Target -> DownloadResult -> String
line year day target result =
  let name = dayName year day target
  in case result of
    Stored _ -> "Stored " ++ name ++ "."
    Cached -> name ++ " is already stored."
    Locked instant -> show year ++ " day " ++ show day ++ " is locked until " ++ instant ++ "."
    Part2NeedsPart1 -> "Part 2 needs the part 1 page."
    NotADay -> show year ++ " day " ++ show day ++ " is not in a listed event."
    NoSession -> "No session is stored."
    Throttled _ instant left -> "Waiting " ++ left ++ ". The next request can go out at " ++ instant ++ "."
    HttpStatus status -> "The server returned " ++ show status ++ "."
    NetworkError message -> "The request failed: " ++ message

dayName :: Int -> Int -> Target -> String
dayName year day target = case target of
  Page part -> show year ++ " day " ++ show day ++ " part " ++ show part
  Input -> "the " ++ show year ++ " day " ++ show day ++ " input"

exitCode :: [DownloadResult] -> ExitCode
exitCode results
  | any hard results = ExitFailure 1
  | any soft results = ExitFailure 2
  | otherwise = ExitSuccess
  where
    hard (HttpStatus _) = True
    hard (NetworkError _) = True
    hard (Throttled _ _ _) = True
    hard _ = False
    soft (Locked _) = True
    soft Part2NeedsPart1 = True
    soft NotADay = True
    soft NoSession = True
    soft _ = False
