{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Aoc.Download hiding (retryAt)
import Aoc.Store
import Control.Exception (ErrorCall (..), try)
import Control.Monad (when)
import Data.IORef
import Data.List (isInfixOf)
import Data.Time (UTCTime, addUTCTime)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Network.HTTP.Client (redirectCount, requestHeaders, method, parseRequest)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.Exit (exitFailure)
import qualified Data.ByteString.Char8 as BS

unlock :: String
unlock = "2025-12-03T05:00:00.000Z"

session :: String
session = "abcdef"

main :: IO ()
main = do
  mapM_ run checks
  putStrLn "aoc-cli tests passed"

run :: (String, IO ()) -> IO ()
run (name, action) = do
  result <- try action
  case result of
    Right () -> pure ()
    Left (ErrorCall message) -> do
      putStrLn (name ++ ": " ++ message)
      exitFailure

checks :: [(String, IO ())]
checks =
  [ ("locked", locked)
  , ("page once", pageOnce)
  , ("part 2 after part 1", part2After)
  , ("input once", inputOnce)
  , ("no wait between page and input", noGap)
  , ("500 and network do not wait", noWaitOnFailure)
  , ("retry-after", retryAfter)
  , ("rate limit", rateLimit)
  , ("wait survives restart", waitSurvives)
  , ("missing session", missingSession)
  , ("wait does not need a session", waitWithoutSession)
  , ("request time is stored first", requestTimeFirst)
  , ("bad day", badDay)
  , ("urls", urls)
  , ("redirects stay off", redirectsStayOff)
  , ("a later wait is kept", laterWaitKept)
  , ("session value", sessionValue)
  ]

type Recorder = (IORef [(String, AdventHeaders)], HttpGet)

recorder :: IO HttpResponse -> IO Recorder
recorder first = do
  handler <- newIORef first
  calls <- newIORef []
  let http url headers = do
        modifyIORef' calls ((url, headers) :)
        action <- readIORef handler
        action
  pure (calls, http)

at :: String -> IO UTCTime
at text = case parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" text of
  Just instant -> pure instant
  Nothing -> error ("bad time " ++ text)

frozen :: String -> IO UTCTime
frozen = at

expect :: (Eq a, Show a) => String -> a -> a -> IO ()
expect label wanted got =
  when (wanted /= got) (error (label ++ "\nwanted " ++ show wanted ++ "\ngot    " ++ show got))

locked :: IO ()
locked = do
  store <- openStore ":memory:"
  (calls, http) <- recorder (pure (HttpResponse 200 "nope" []))
  result <- download store http (frozen "2025-12-03T04:59:59.999Z") 2025 3 (Page 1)
  input <- download store http (frozen "2025-12-03T04:59:59.999Z") 2025 3 Input
  expect "page" (Locked unlock) result
  expect "input" (Locked unlock) input
  expect "calls" [] =<< readIORef calls
  expect "stamp" Nothing =<< lastRequestAt store
  closeStore store

pageOnce :: IO ()
pageOnce = do
  store <- openStore ":memory:"
  setSessionId store session >>= expect "session" (Right ())
  (calls, http) <- recorder (pure (HttpResponse 200 "<article>part one</article>" []))
  result <- download store http (frozen unlock) 2025 3 (Page 1)
  expect "result" (Stored "<article>part one</article>") result
  got <- page store 2025 3 1
  expect "stored" (Just "<article>part one</article>") got
  sent <- readIORef calls
  expect "calls" [(pageUrl, AdventHeaders userAgent ("session=" ++ session))] (reverse sent)
  closeStore store

part2After :: IO ()
part2After = do
  store <- openStore ":memory:"
  setSessionId store session >>= expect "session" (Right ())
  bodies <- newIORef ["<article>part one</article>", "<article>both parts</article>"]
  (calls, http) <- recorder $ do
    next <- readIORef bodies
    case next of
      body : rest -> do
        writeIORef bodies rest
        pure (HttpResponse 200 body [])
      [] -> error "no body"
  early <- download store http (frozen unlock) 2025 3 (Page 2)
  expect "early" Part2NeedsPart1 early
  _ <- download store http (frozen unlock) 2025 3 (Page 1)
  later <- download store http (frozen unlock) 2025 3 (Page 2)
  expect "later" (Stored "<article>both parts</article>") later
  sent <- readIORef calls
  expect "urls" [pageUrl, pageUrl] (map fst (reverse sent))
  closeStore store

inputOnce :: IO ()
inputOnce = do
  store <- openStore ":memory:"
  setSessionId store session >>= expect "session" (Right ())
  (calls, http) <- recorder (pure (HttpResponse 200 "10\n20\n" []))
  result <- download store http (frozen unlock) 2025 3 Input
  expect "result" (Stored "10\n20\n") result
  again <- download store http (frozen unlock) 2025 3 Input
  expect "cached" Cached again
  sent <- readIORef calls
  expect "urls" [inputUrl] (map fst (reverse sent))
  closeStore store

noGap :: IO ()
noGap = do
  store <- openStore ":memory:"
  setSessionId store session >>= expect "session" (Right ())
  (calls, http) <- recorder (pure (HttpResponse 200 "10\n" []))
  _ <- download store http (frozen unlock) 2025 3 (Page 1)
  input <- download store http (frozen unlock) 2025 3 Input
  expect "input" (Stored "10\n") input
  expect "wait" Nothing =<< retryAt store
  cachedPage <- download store http (frozen unlock) 2025 3 (Page 1)
  cachedInput <- download store http (frozen unlock) 2025 3 Input
  expect "cached page" Cached cachedPage
  expect "cached input" Cached cachedInput
  expect "stamp" (Just unlock) =<< lastRequestAt store
  sent <- readIORef calls
  expect "urls" [pageUrl, inputUrl] (map fst (reverse sent))
  closeStore store

noWaitOnFailure :: IO ()
noWaitOnFailure = do
  store <- openStore ":memory:"
  setSessionId store session >>= expect "session" (Right ())
  mode <- newIORef ("500" :: String)
  (calls, http) <- recorder $ do
    which <- readIORef mode
    case which of
      "500" -> pure (HttpResponse 500 "no" [])
      "throw" -> ioError (userError "down")
      _ -> pure (HttpResponse 200 "10\n" [])
  failed <- download store http (frozen unlock) 2025 3 (Page 1)
  expect "500" (HttpStatus 500) failed
  expect "no page" Nothing =<< page store 2025 3 1
  expect "no wait" Nothing =<< retryAt store
  writeIORef mode "throw"
  thrown <- download store http (frozen unlock) 2025 3 Input
  case thrown of
    NetworkError _ -> pure ()
    other -> error ("expected a network error, got " ++ show other)
  expect "still no wait" Nothing =<< retryAt store
  writeIORef mode "ok"
  got <- download store http (frozen unlock) 2025 3 Input
  expect "recovered" (Stored "10\n") got
  sent <- readIORef calls
  expect "count" 3 (length sent)
  closeStore store

retryAfter :: IO ()
retryAfter = do
  store <- openStore ":memory:"
  setSessionId store session >>= expect "session" (Right ())
  mode <- newIORef False
  (calls, http) <- recorder $ do
    done <- readIORef mode
    if done
      then pure (HttpResponse 200 "<article>later</article>" [])
      else pure (HttpResponse 429 "slow down" [("Retry-After", "120")])
  now <- newIORef =<< at unlock
  let clock = readIORef now
  first <- download store http clock 2025 3 (Page 1)
  expect "first" (Throttled 120000 "2025-12-03T05:02:00.000Z" "2 minutes") first
  expect "unstored" Nothing =<< page store 2025 3 1
  modifyIORef' now (addUTCTime 60)
  second <- download store http clock 2025 3 Input
  expect "second" (Throttled 60000 "2025-12-03T05:02:00.000Z" "1 minute") second
  writeIORef now =<< at "2025-12-03T05:01:59.001Z"
  third <- download store http clock 2025 3 (Page 1)
  case third of
    Throttled remaining _ left -> do
      expect "left" "1 second" left
      when (remaining > 1000) (error ("remaining too large: " ++ show remaining))
    other -> error (show other)
  writeIORef now =<< at "2025-12-03T05:02:00.000Z"
  writeIORef mode True
  fourth <- download store http clock 2025 3 (Page 1)
  expect "later" (Stored "<article>later</article>") fourth
  expect "cleared" Nothing =<< retryAt store
  sent <- readIORef calls
  expect "count" 2 (length sent)
  closeStore store

rateLimit :: IO ()
rateLimit = do
  store <- openStore ":memory:"
  setSessionId store session >>= expect "session" (Right ())
  mode <- newIORef False
  (calls, http) <- recorder $ do
    limited <- readIORef mode
    pure $ if limited
      then HttpResponse 429 "slow down" [("RateLimit", "\"default\";r=0;t=30, \"spare\";r=4;t=90")]
      else HttpResponse 429 "slow down" []
  bare <- download store http (frozen unlock) 2025 3 Input
  expect "bare" (HttpStatus 429) bare
  writeIORef mode True
  spent <- download store http (frozen unlock) 2025 3 Input
  case spent of
    Throttled _ instant left -> do
      expect "instant" "2025-12-03T05:00:30.000Z" instant
      expect "left" "30 seconds" left
    other -> error (show other)
  moment <- at unlock
  later <- at "2025-12-03T05:01:00.000Z"
  expect "later header" (Just later)
    (serverRetryAt [("Retry-After", "Wed, 03 Dec 2025 05:01:00 GMT"), ("ratelimit", "\"default\";r=0;t=30")] moment)
  expect "zero" Nothing (serverRetryAt [("retry-after", "0")] moment)
  expect "spare" Nothing (serverRetryAt [("ratelimit", "\"default\";r=2;t=30")] moment)
  expect "garbage" Nothing (serverRetryAt [("retry-after", "not a date")] moment)
  sent <- readIORef calls
  expect "count" 2 (length sent)
  closeStore store

waitSurvives :: IO ()
waitSurvives = do
  root <- getTemporaryDirectory
  let dir = root ++ "/aoc-cli-test"
      file = dir ++ "/advent.db"
  createDirectoryIfMissing True dir
  (calls, http) <- recorder (pure (HttpResponse 429 "slow down" [("Retry-After", "120")]))
  firstStore <- openStore file
  setSessionId firstStore session >>= expect "session" (Right ())
  _ <- download firstStore http (frozen unlock) 2025 3 (Page 1)
  closeStore firstStore
  second <- openStore file
  again <- download second http (frozen "2025-12-03T05:01:00.000Z") 2025 3 (Page 1)
  expect "again" (Throttled 60000 "2025-12-03T05:02:00.000Z" "1 minute") again
  expect "stamp" (Just unlock) =<< lastRequestAt second
  closeStore second
  removeDirectoryRecursive dir
  sent <- readIORef calls
  expect "count" 1 (length sent)

waitWithoutSession :: IO ()
waitWithoutSession = do
  store <- openStore ":memory:"
  setRetryAt store "2025-12-03T05:02:00.000Z"
  (calls, http) <- recorder (pure (HttpResponse 200 "10\n" []))
  result <- download store http (frozen "2025-12-03T05:01:00.000Z") 2025 3 Input
  expect "throttled" (Throttled 60000 "2025-12-03T05:02:00.000Z" "1 minute") result
  expect "session" Nothing =<< sessionId store
  expect "calls" [] =<< readIORef calls
  closeStore store

missingSession :: IO ()
missingSession = do
  store <- openStore ":memory:"
  (calls, http) <- recorder (pure (HttpResponse 200 "10\n" []))
  pageResult <- download store http (frozen unlock) 2025 3 (Page 1)
  inputResult <- download store http (frozen unlock) 2025 3 Input
  expect "page" NoSession pageResult
  expect "input" NoSession inputResult
  expect "stamp" Nothing =<< lastRequestAt store
  expect "calls" [] =<< readIORef calls
  closeStore store

requestTimeFirst :: IO ()
requestTimeFirst = do
  store <- openStore ":memory:"
  setSessionId store session >>= expect "session" (Right ())
  let http _ _ = do
        expect "stamp" (Just unlock) =<< lastRequestAt store
        pure (HttpResponse 200 "10\n" [])
  _ <- download store http (frozen unlock) 2025 3 Input
  closeStore store

badDay :: IO ()
badDay = do
  store <- openStore ":memory:"
  setSessionId store session >>= expect "session" (Right ())
  (calls, http) <- recorder (pure (HttpResponse 200 "no" []))
  expect "2026 day 13" NotADay =<< download store http (frozen "2026-12-13T05:00:00.000Z") 2026 13 (Page 1)
  expect "2014" NotADay =<< download store http (frozen unlock) 2014 1 (Page 1)
  expect "day 32" NotADay =<< download store http (frozen unlock) 2025 32 Input
  expect "day 25 of 2015 is a day" (Right "https://adventofcode.com/2015/day/25/input") (puzzleUrl 2015 25 Input)
  expect "calls" [] =<< readIORef calls
  closeStore store

urls :: IO ()
urls = do
  expect "page" (Right "https://adventofcode.com/2025/day/12") (puzzleUrl 2025 12 (Page 1))
  expect "input" (Right "https://adventofcode.com/2015/day/25/input") (puzzleUrl 2015 25 Input)
  mapM_ refuse
    [ ("POST", "https://adventofcode.com/2025/day/3")
    , ("GET", "http://adventofcode.com/2025/day/3")
    , ("GET", "https://example.com/2025/day/3")
    , ("GET", "https://www.adventofcode.com/2025/day/3")
    , ("GET", "https://adventofcode.com/2025/day/3/answer")
    , ("GET", "https://adventofcode.com/2025/day/3?x=1")
    , ("GET", "https://user:pass@adventofcode.com/2025/day/3")
    ]
  where
    refuse (verb, url) = case assertAllowedRequest verb url of
      Left _ -> pure ()
      Right () -> error ("allowed " ++ verb ++ " " ++ url)

redirectsStayOff :: IO ()
redirectsStayOff = do
  base <- parseRequest pageUrl
  let request = prepareRequest (AdventHeaders userAgent "session=ab") base
  expect "method" "GET" (BS.unpack (method request))
  expect "redirects" 0 (redirectCount request)
  let headerText = show (requestHeaders request)
  when (not (userAgent `isInfixOf` headerText)) (error headerText)

laterWaitKept :: IO ()
laterWaitKept = do
  store <- openStore ":memory:"
  setSessionId store session >>= expect "session" (Right ())
  let http _ _ = do
        setRetryAt store "2025-12-03T05:10:00.000Z"
        pure (HttpResponse 429 "slow down" [("Retry-After", "10")])
  result <- download store http (frozen unlock) 2025 3 (Page 1)
  expect "kept" (Just "2025-12-03T05:10:00.000Z") =<< retryAt store
  case result of
    Throttled _ instant _ -> expect "reports the longer wait" "2025-12-03T05:10:00.000Z" instant
    other -> error (show other)
  closeStore store

sessionValue :: IO ()
sessionValue = do
  store <- openStore ":memory:"
  setSessionId store "  abc  " >>= expect "trim" (Right ())
  expect "stored" (Just "abc") =<< sessionId store
  setSessionId store "nope!" >>= expect "reject" (Left "session id must be the hex value of the session cookie")
  expect "unchanged" (Just "abc") =<< sessionId store
  closeStore store

pageUrl :: String
pageUrl = "https://adventofcode.com/2025/day/3"

inputUrl :: String
inputUrl = "https://adventofcode.com/2025/day/3/input"
