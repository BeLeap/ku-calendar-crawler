{-# LANGUAGE OverloadedStrings #-}
module Targets (Target(..), parseTargets, resolveRequestedTargets, usage) where

import Data.Char (isDigit)
import qualified Data.Map as M
import Data.Maybe (listToMaybe, mapMaybe)
import qualified Data.Text as T
import qualified Text.XML as XML
import Text.XML.Cursor
import Control.Monad (when)

data Target = Required String String | Optional String String
  deriving (Eq, Show)

usage :: String
usage = "Usage: nix run -- YEAR TERM [YEAR TERM ...] [--if-available YEAR TERM ...] (TERM: 1 or 2)"

parseTargets :: [String] -> Either String [Target]
parseTargets [] = Left "At least one year/term pair is required."
parseTargets args = go args
  where
    go [] = Right []
    go ("--if-available":rest) = pair Optional rest
    go rest = pair Required rest
    pair constructor (year:term:rest)
      | length year /= 4 || not (all isDigit year) || take 1 year == "0" =
          Left ("Invalid year: " ++ year)
      | term /= "1" && term /= "2" = Left ("Invalid term: " ++ term)
      | otherwise = (constructor year term :) <$> go rest
    pair _ _ = Left "Each year must be followed by a term."

-- Only explicitly optional targets may be absent from the actual selector.
-- Network failures, missing selector, and required targets remain errors.
resolveRequestedTargets :: XML.Document -> [Target] -> Either String ([(String, String, String)], [(String, String)])
resolveRequestedTargets document requested = do
  when (M.null categories) (Left "No academic semester options found")
  resolved <- traverse resolve requested
  let targets = [target | Right target <- resolved]
      unavailable = [target | Left target <- resolved]
  when (null targets) (Left "No requested schedules available")
  pure (targets, unavailable)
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
    resolve request =
      let (year, term) = case request of
            Required y t -> (y, t)
            Optional y t -> (y, t)
      in case M.lookup (year, term) categories of
        Just category -> Right (Right (year, term, category))
        Nothing -> case request of
          Optional _ _ -> Right (Left (year, term))
          Required _ _ -> Left ("Schedule not available for " ++ year ++ "-" ++ term)
