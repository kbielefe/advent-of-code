module Aoc.Download
  ( DownloadResult (..)
  , HttpGet
  , HttpResponse (..)
  , AdventHeaders (..)
  , Target (..)
  , userAgent
  , puzzleUrl
  , assertAllowedRequest
  , RequestNotAllowed (..)
  , unlocksAt
  , serverRetryAt
  , nextRequestWait
  , prepareRequest
  , download
  , httpGet
  , liveHttp
  ) where

import Aoc.Events (isEventDay)
import Aoc.Store (Store)
import qualified Aoc.Store as Store
import Control.Applicative ((<|>))
import Control.Exception (Exception, SomeException, displayException, throwIO, try)
import Data.CaseInsensitive (foldedCase, mk)
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isDigit, isSpace)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time
  ( UTCTime
  , addUTCTime
  , defaultTimeLocale
  , diffUTCTime
  , formatTime
  , parseTimeM
  )
import Network.HTTP.Client
  ( Manager
  , Request
  , httpLbs
  , method
  , newManager
  , parseRequest
  , redirectCount
  , requestHeaders
  , responseBody
  , responseHeaders
  , responseStatus
  )
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (statusCode)

-- Names Karl and this tool. The README states the same value.
userAgent :: String
userAgent =
  "advent-of-code (https://github.com/kbielefe/advent-of-code) by Karl Bielefeldt <karl.bielefeldt@gmail.com>"

data HttpResponse = HttpResponse
  { httpStatus :: Int
  , httpBody :: Text
  , httpHeaders :: [(String, String)]
  }
  deriving (Eq, Show)

data AdventHeaders = AdventHeaders
  { headerUserAgent :: String
  , headerCookie :: String
  }
  deriving (Eq, Show)

-- GET only. The client never asks this function to follow a redirect or use another method.
type HttpGet = String -> AdventHeaders -> IO HttpResponse

data DownloadResult
  = Stored Text
  | Cached
  | Locked String
  | Part2NeedsPart1
  | NotADay
  | NoSession
  | Throttled
      { remainingMs :: Int
      , retryAt :: String
      , timeLeft :: String
      }
  | HttpStatus Int
  | NetworkError String
  deriving (Eq, Show)

data Target = Page Int | Input
  deriving (Eq, Show)

data RequestNotAllowed = RequestNotAllowed String
  deriving (Eq, Show)

instance Exception RequestNotAllowed

-- The only allowed calls are GET https://adventofcode.com/YEAR/day/DAY
-- and GET https://adventofcode.com/YEAR/day/DAY/input.
assertAllowedRequest :: String -> String -> Either RequestNotAllowed ()
assertAllowedRequest verb url
  | verb /= "GET" = Left (RequestNotAllowed ("refused method " ++ verb))
  | otherwise = checkUrl url

checkUrl :: String -> Either RequestNotAllowed ()
checkUrl url = case splitUrl url of
  Just ("https", "adventofcode.com", path) -> checkPath path
  Just (scheme, host, _) -> Left (RequestNotAllowed ("refused host " ++ scheme ++ "://" ++ host))
  Nothing -> Left (RequestNotAllowed ("refused URL " ++ url))

-- scheme, host, and path. A port, a user, a query, or a fragment is refused.
splitUrl :: String -> Maybe (String, String, String)
splitUrl url = case break (== ':') url of
  (scheme, ':' : '/' : '/' : rest) ->
    let (host, path) = break (== '/') rest
    in if null host || any (`elem` ":?#@") host || any (`elem` "?#") path
      then Nothing
      else Just (scheme, host, if null path then "/" else path)
  _ -> Nothing

pathParts :: String -> Maybe (Int, Int, Maybe String)
pathParts path = case path of
  '/' : rest -> case break (== '/') rest of
    (yearText, '/' : 'd' : 'a' : 'y' : '/' : dayRest)
      | Just year <- readNatural yearText -> case break (== '/') dayRest of
          (dayText, "")
            | Just day <- readNatural dayText -> Just (year, day, Nothing)
          (dayText, '/' : "input")
            | Just day <- readNatural dayText -> Just (year, day, Just "input")
          _ -> Nothing
    _ -> Nothing
  _ -> Nothing

readNatural :: String -> Maybe Int
readNatural text = case text of
  '0' : _ -> Nothing
  digit : _ | all isDigit text && isDigit digit -> Just (read text)
  _ -> Nothing

checkPath :: String -> Either RequestNotAllowed ()
checkPath path = case pathParts path of
  Just (year, day, Nothing)
    | year >= 2015 && day >= 1 && day <= 31 -> Right ()
  Just (year, day, Just "input")
    | year >= 2015 && day >= 1 && day <= 31 -> Right ()
  _ -> Left (RequestNotAllowed ("refused path " ++ path))

puzzleUrl :: Int -> Int -> Target -> Either RequestNotAllowed String
puzzleUrl year day target = do
  assertPuzzleDay year day
  let path = case target of
        Page _ -> "/" ++ show year ++ "/day/" ++ show day
        Input -> "/" ++ show year ++ "/day/" ++ show day ++ "/input"
      url = "https://adventofcode.com" ++ path
  assertAllowedRequest "GET" url
  pure url

download :: Store -> HttpGet -> IO UTCTime -> Int -> Int -> Target -> IO DownloadResult
download store http now year day target = do
  ready <- prepare store now year day target
  case ready of
    Left result -> pure result
    Right (url, session) -> do
      fetchedAt <- formatIso <$> now
      Store.setLastRequestAt store fetchedAt
      fetched <- try (http url (AdventHeaders userAgent ("session=" ++ session)))
      case fetched of
        Left err -> pure (NetworkError (displayException (err :: SomeException)))
        Right response -> finish store now year day target fetchedAt response

finish :: Store -> IO UTCTime -> Int -> Int -> Target -> String -> HttpResponse -> IO DownloadResult
finish store now year day target fetchedAt response
  | httpStatus response /= 200 = do
      current <- now
      rememberServerWait store current (httpHeaders response)
      limited <- throttle store current
      pure (fromMaybe (HttpStatus (httpStatus response)) limited)
  | otherwise = do
      Store.clearRetryAt store
      let text = httpBody response
      case target of
        Page part -> Store.putPage store year day part text (Text.pack fetchedAt)
        Input -> Store.putOfficialInput store year day text
      pure (Stored text)

prepare :: Store -> IO UTCTime -> Int -> Int -> Target -> IO (Either DownloadResult (String, String))
prepare store now year day target
  | not (isEventDay year day) = pure (Left NotADay)
  | otherwise = do
      have <- alreadyHave store year day target
      current <- now
      let opensAt = unlocksAt year day
      if have
        then pure (Left Cached)
        else if current < opensAt
          then pure (Left (Locked (formatIso opensAt)))
          else case target of
            Page 2 -> do
              first <- Store.page store year day 1
              case first of
                Nothing -> pure (Left Part2NeedsPart1)
                Just _ -> afterGate store current year day target
            _ -> afterGate store current year day target

afterGate :: Store -> UTCTime -> Int -> Int -> Target -> IO (Either DownloadResult (String, String))
afterGate store current year day target = do
  limited <- throttle store current
  case limited of
    Just wait -> pure (Left wait)
    Nothing -> do
      session <- Store.sessionId store
      case session of
        Nothing -> pure (Left NoSession)
        Just value -> case puzzleUrl year day target of
          Left err -> pure (Left (NetworkError (show err)))
          Right url -> pure (Right (url, value))

alreadyHave :: Store -> Int -> Int -> Target -> IO Bool
alreadyHave store year day target = case target of
  Page part -> fmap (maybe False (const True)) (Store.page store year day part)
  Input -> fmap (maybe False (const True)) (Store.officialInput store year day)

-- Keep the later deadline. A second 429 must not shorten a wait the server already asked for.
rememberServerWait :: Store -> UTCTime -> [(String, String)] -> IO ()
rememberServerWait store current headers = case serverRetryAt headers current of
  Nothing -> pure ()
  Just proposed -> do
    existing <- Store.retryAt store
    case existing >>= parseIso of
      Just stored | stored > proposed -> pure ()
      _ -> Store.setRetryAt store (formatIso proposed)

throttle :: Store -> UTCTime -> IO (Maybe DownloadResult)
throttle store current = do
  stored <- Store.retryAt store
  pure (nextRequestWait stored current)

-- Wait only until the instant the server named. A past instant is not a wait.
nextRequestWait :: Maybe String -> UTCTime -> Maybe DownloadResult
nextRequestWait Nothing _ = Nothing
nextRequestWait (Just stored) current = case parseIso stored of
  Nothing -> error ("stored retry time is not a timestamp: " ++ stored)
  Just instant ->
    let remaining = ceiling (diffUTCTime instant current * 1000) :: Int
    in if remaining <= 0
      then Nothing
      else Just (Throttled remaining (formatIso instant) (formatTimeLeft remaining))

-- The instant this client may send again, from Retry-After or from a RateLimit policy whose remaining count is 0.
-- Retry-After is a delay in seconds or an HTTP date. RateLimit t is seconds until that policy's window resets.
serverRetryAt :: [(String, String)] -> UTCTime -> Maybe UTCTime
serverRetryAt headers current =
  let times = retryAfterTimes ++ rateLimitTimes
      retryAfterTimes = maybe [] (\value -> maybe [] (: []) (parseRetryAfter value current)) (headerValue "retry-after" headers)
      rateLimitTimes = maybe [] (\value -> maybe [] (: []) (parseSpentRateLimit value current)) (headerValue "ratelimit" headers)
  in case times of
    [] -> Nothing
    _ | latest <- maximum times, latest > current -> Just latest
    _ -> Nothing

headerValue :: String -> [(String, String)] -> Maybe String
headerValue name headers = lookup name [(map toLower key, value) | (key, value) <- headers]
  where
    toLower c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c

parseRetryAfter :: String -> UTCTime -> Maybe UTCTime
parseRetryAfter raw current =
  let text = trim raw
  in if all isDigit text && not (null text)
    then if text == "0" then Nothing else Just (addUTCTime (fromInteger (read text)) current)
    else parseHttpDate text

parseSpentRateLimit :: String -> UTCTime -> Maybe UTCTime
parseSpentRateLimit value current =
  let waits =
        [ addUTCTime (fromInteger seconds) current
        | policy <- splitRateLimitPolicies value
        , fieldValue 'r' policy == Just 0
        , Just seconds <- [fieldValue 't' policy]
        , seconds > 0
        ]
  in case waits of
    [] -> Nothing
    _ -> Just (maximum waits)

splitRateLimitPolicies :: String -> [String]
splitRateLimitPolicies value = go False "" value
  where
    go _ current [] = [reverse current]
    go quoted current ('"' : rest) = go (not quoted) ('"' : current) rest
    go False current (',' : rest) = reverse current : go False "" rest
    go quoted current (c : rest) = go quoted (c : current) rest

-- A field counts only at the start of a policy or after a comma or semicolon.
fieldValue :: Char -> String -> Maybe Integer
fieldValue key = go True
  where
    go _ [] = Nothing
    go atBound source@(c : rest)
      | atBound, Just n <- matchField key source = Just n
      | c == ',' || c == ';' = go True rest
      | otherwise = go False rest

matchField :: Char -> String -> Maybe Integer
matchField key source = case dropWhile isSpace source of
  c : after | c == key -> case dropWhile isSpace after of
    '=' : afterEq -> case span isDigit (dropWhile isSpace afterEq) of
      (digits@(_ : _), _) -> Just (read digits)
      _ -> Nothing
    _ -> Nothing
  _ -> Nothing

-- Unlock is 05:00 UTC on that December day.
unlocksAt :: Int -> Int -> UTCTime
unlocksAt year day =
  case parseIso (show year ++ "-12-" ++ pad2 day ++ "T05:00:00.000Z") of
    Just instant -> instant
    Nothing -> error "unlock time did not parse"

assertPuzzleDay :: Int -> Int -> Either RequestNotAllowed ()
assertPuzzleDay year day
  | year < 2015 = Left (RequestNotAllowed ("year must be an integer from 2015, got " ++ show year))
  | day < 1 || day > 31 = Left (RequestNotAllowed ("day must be a December day from 1 to 31, got " ++ show day))
  | otherwise = Right ()

prepareRequest :: AdventHeaders -> Request -> Request
prepareRequest headers request =
  request
    { method = BS.pack "GET"
    , redirectCount = 0
    , requestHeaders =
        [ (mk (BS.pack "User-Agent"), BS.pack (headerUserAgent headers))
        , (mk (BS.pack "Cookie"), BS.pack (headerCookie headers))
        ]
    }

httpGet :: IO Manager -> HttpGet
httpGet managerIO url headers = do
  case assertAllowedRequest "GET" url of
    Left err -> throwIO err
    Right () -> do
      manager <- managerIO
      request <- parseRequest url
      response <- httpLbs (prepareRequest headers request) manager
      let headersOut =
            [ (BS.unpack (foldedCase name), BS.unpack value)
            | (name, value) <- responseHeaders response
            , BS.map lower (foldedCase name) `elem` [BS.pack "retry-after", BS.pack "ratelimit"]
            ]
      pure HttpResponse
        { httpStatus = statusCode (responseStatus response)
        , httpBody = decodeUtf8With lenientDecode (LBS.toStrict (responseBody response))
        , httpHeaders = headersOut
        }

newTlsManager :: IO Manager
newTlsManager = newManager tlsManagerSettings

-- Production transport. Redirects are not followed, so a 3xx cannot wander off the two allowed paths.
liveHttp :: HttpGet
liveHttp = httpGet newTlsManager

formatIso :: UTCTime -> String
formatIso instant =
  formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S" instant ++ "." ++ milliseconds instant ++ "Z"

milliseconds :: UTCTime -> String
milliseconds instant =
  let formatted = formatTime defaultTimeLocale "%Q" instant
      digits = take 3 (drop 1 formatted ++ "000")
  in digits

formatTimeLeft :: Int -> String
formatTimeLeft remaining =
  let totalSeconds = (remaining + 999) `div` 1000
      minutes = totalSeconds `div` 60
      seconds = totalSeconds `mod` 60
  in if minutes == 0
    then unit seconds "second"
    else if seconds == 0
      then unit minutes "minute"
      else unit minutes "minute" ++ " " ++ unit seconds "second"

unit :: Int -> String -> String
unit count word = show count ++ " " ++ word ++ (if count == 1 then "" else "s")

parseIso :: String -> Maybe UTCTime
parseIso text =
  parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" text

parseHttpDate :: String -> Maybe UTCTime
parseHttpDate text =
  foldr (\fmt acc -> parseTimeM False defaultTimeLocale fmt text <|> acc) Nothing
    [ "%a, %d %b %Y %H:%M:%S GMT"
    , "%Y-%m-%dT%H:%M:%S%QZ"
    , "%Y-%m-%dT%H:%M:%SZ"
    ]

pad2 :: Int -> String
pad2 n = if n < 10 then '0' : show n else show n

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

lower :: Char -> Char
lower c
  | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
  | otherwise = c
