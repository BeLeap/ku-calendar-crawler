{-# LANGUAGE OverloadedStrings #-}
module Targets (parseTargets, resolveTargets, usage) where

import Data.Char (isDigit)
import qualified Data.Map as M
import Data.Maybe (listToMaybe, mapMaybe)
import qualified Data.Text as T
import qualified Text.XML as XML
import Text.XML.Cursor

usage :: String -> String
usage program = "Usage: " ++ program ++ " YEAR TERM [YEAR TERM ...] (TERM: 1 or 2)"

parseTargets :: [String] -> Either String [(String, String)]
parseTargets [] = Left "At least one year/term pair is required."
parseTargets args = go args
  where
    go [] = Right []
    go (year:term:rest)
      | length year /= 4 || not (all isDigit year) || take 1 year == "0" =
          Left ("Invalid year: " ++ year)
      | term /= "1" && term /= "2" = Left ("Invalid term: " ++ term)
      | otherwise = ((year, term) :) <$> go rest
    go _ = Left "Each year must be followed by a term."

resolveTargets :: XML.Document -> [(String, String)] -> Either String [(String, String, String)]
resolveTargets document = traverse resolve
  where
    options = fromDocument document $// attributeIs "id" "sCateYear" &// element "option"
    categories = M.fromList $ mapMaybe fromOption options
    fromOption option = do
      year <- listToMaybe $ attribute "data-year" option
      term <- listToMaybe $ attribute "data-term" option
      category <- listToMaybe $ attribute "value" option
      if T.null category
        then Nothing
        else Just ((T.unpack year, T.unpack term), T.unpack category)
    resolve (year, term) =
      case M.lookup (year, term) categories of
        Just category -> Right (year, term, category)
        Nothing -> Left ("Schedule not available for " ++ year ++ "-" ++ term)
