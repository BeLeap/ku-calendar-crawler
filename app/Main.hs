{-# LANGUAGE OverloadedStrings #-}
module Main where

import Network.HTTP.Simple (parseRequest, setRequestQueryString, setRequestHeaders, httpSink)
import Network.HTTP.Client (Request)
import Text.HTML.DOM (sinkDoc)
import qualified Data.Text as T
import qualified Data.ByteString.Lazy as BL
import qualified Text.XML
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (getCurrentTime)
import System.Environment (getArgs, getProgName)
import System.Exit (die, exitSuccess)
import Control.Monad (when)
import Targets (parseTargets, resolveTargets, usage)
import Calendar (parseDocument, renderCalendar)

scheduleRequest :: IO Request
scheduleRequest =
  setRequestHeaders [("User-Agent", "curl/8.14.1")]
    <$> parseRequest "https://registrar.korea.ac.kr/eduinfo/affairs/schedule.do"

buildRequest :: String -> String -> String -> IO Request
buildRequest year term category = do
  request' <- scheduleRequest
  pure
    $ setRequestQueryString
      [ ("cYear", Just $ encodeUtf8 $ T.pack year)
      , ("hakGi", Just $ encodeUtf8 $ T.pack term)
      , ("srCategoryId1", Just $ encodeUtf8 $ T.pack category)
      ]
    $ request'

crawl :: (String, String, String) -> IO Text.XML.Document
crawl (year, term, category) = do
  request <- buildRequest year term category
  httpSink request $ const sinkDoc

main :: IO ()
main = do
  args <- getArgs
  program <- getProgName
  let help = usage program
  when (args == ["--help"] || args == ["-h"]) $ putStrLn help >> exitSuccess
  requested <- either (\err -> die (err ++ "\n" ++ help)) pure (parseTargets args)
  schedule <- scheduleRequest >>= (\request -> httpSink request $ const sinkDoc)
  targets <- either die pure (resolveTargets schedule requested)
  infos <- mapM (\target@(year, term, _) -> do
    document <- crawl target
    events <- either die pure (parseDocument (read year) term document)
    when (null events) $ die ("No events found for " ++ year ++ "-" ++ term)
    pure events) targets
  now <- getCurrentTime
  BL.writeFile "result.ics" (renderCalendar now (concat infos))
