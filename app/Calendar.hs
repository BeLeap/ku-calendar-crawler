{-# LANGUAGE OverloadedStrings #-}
module Calendar (ScheduleEvent(..), parseDocument, generateIcalEvents, renderCalendar) where

import Text.XML.Cursor
import Data.Text (strip)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.List (mapAccumL)
import Data.Char (isSpace)
import Text.Read (readMaybe)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Text.ICalendar
import Data.Default (def)
import Data.Time (Day, UTCTime, fromGregorianValid, addDays)
import Data.Version (makeVersion)
import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.ByteString.Lazy as BL
import qualified Text.XML as XML

-- Calendar dates are inclusive as printed by the registrar. Keep the old UID
-- format for ordinary rows; normalise same-day ranges and explicit months.
data ScheduleEvent = ScheduleEvent Day (Maybe Day) T.Text TL.LazyText
  deriving (Eq, Show)

parseMonth :: T.Text -> Maybe Int
parseMonth input = readMaybe (T.unpack (T.dropEnd 1 input))

-- Date tokens can be D(weekday) or M.D(weekday).
dateToken :: Int -> T.Text -> Maybe (Int, Int, Bool)
dateToken defaultMonth token = do
  let (date, weekday) = T.breakOn "(" token
  if not (T.null weekday) && not (T.isSuffixOf ")" weekday)
    then Nothing
    else case T.splitOn "." date of
      [d] -> (,,) defaultMonth <$> number d <*> pure False
      [m, d] -> (,,) <$> number m <*> number d <*> pure True
      _ -> Nothing
  where
    number = readMaybe . T.unpack

-- The academic year begins in March; semester 2 begins in August.
eventYear :: Integer -> String -> Int -> Integer
eventYear year term month
  | term == "2" && month < 8 = year + 1
  | otherwise = year

parseEvent :: Integer -> String -> Int -> T.Text -> T.Text -> Maybe ScheduleEvent
parseEvent year term month raw title = do
  let fields = T.splitOn "~" (T.filter (not . isSpace) raw)
  (startToken, endToken) <- case fields of
    [s] -> Just (s, Nothing)
    [s, e] -> Just (s, Just e)
    _ -> Nothing
  (sm, sd, _) <- dateToken month startToken
  let sy = eventYear year term sm
  start <- fromGregorianValid sy sm sd
  (end, uidRange) <- case endToken of
    Nothing -> Just (Nothing, "Single-" ++ show sd)
    Just token -> do
      (endMonth, ed, explicit) <- dateToken sm token
      -- When the source omits an end month, a decreasing day rolls forward.
      let em = if not explicit && ed < sd then sm `mod` 12 + 1 else endMonth
          ey = if sm == 12 && em == 1 then sy + 1 else eventYear year term em
      lastDay <- fromGregorianValid ey em ed
      if lastDay < start then Nothing else
        Just (Just lastDay, if start == lastDay then "Single-" ++ show sd else
          "Double-" ++ show sd ++ "-" ++
          (if sm == em then show ed else show em ++ "." ++ show ed))
  let uid = TL.pack (T.unpack title ++ "|" ++ show sy ++ "|" ++ show sm ++ "|" ++ uidRange ++ "|ku-calendar-crawler@beleap.dev")
  pure (ScheduleEvent start end title uid)

extractRow :: Cursor -> Maybe (T.Text, T.Text, T.Text)
extractRow row = do
  date <- listToMaybe $ row $// attributeIs "class" "des dateInfo" &/ content
  title <- listToMaybe $ row $// attributeIs "class" "des" &// element "div" &/ content
  let month = fromMaybe "" $ listToMaybe $ map strip $ row $// element "th" &// element "span" &/ content
  pure (month, strip date, strip title)

parseDocument :: Integer -> String -> XML.Document -> Either String [ScheduleEvent]
parseDocument year term document =
  traverse toEvent withMonth
  where
    rows = mapMaybe extractRow (fromDocument document $// element "table" &// element "tr")
    (_, withMonth) = mapAccumL step "" rows
    step previous (month, date, title) =
      let current = if T.null month then previous else month
      in (current, (current, date, title))
    toEvent (month, date, title) =
      case parseMonth month >>= \m -> parseEvent year term m date title of
        Just event -> Right event
        Nothing -> Left ("Invalid schedule date: " ++ T.unpack month ++ " " ++ T.unpack date ++ " (" ++ T.unpack title ++ ")")

generateIcalEvents :: UTCTime -> [ScheduleEvent] -> [((TL.LazyText, Maybe (Either Date DateTime)), VEvent)]
generateIcalEvents now = map (
        \(ScheduleEvent startDay endDay title uid) ->
          let
            start = Just (DTStartDate (Date startDay) def)
            end = fmap (\d -> DTEndDate (Date (addDays 1 d)) def) endDay
          in ((uid, Nothing), VEvent {
            veDTStamp = DTStamp now def,
            veUID = UID uid def,
            veClass = Class Public def,
            veDTStart = start,
            veCreated = Nothing,
            veDescription = Nothing,
            veGeo = Nothing,
            veLastMod = Nothing,
            veLocation = Nothing,
            veOrganizer = Nothing,
            vePriority = def,
            veSeq = def,
            veStatus = Nothing,
            veSummary = Just (Summary (TL.fromStrict title) Nothing Nothing def),
            veTransp = def,
            veUrl = Nothing,
            veRecurId = Nothing,
            veRRule = S.empty,
            veDTEndDuration = fmap Left end,
            veAttach = S.empty,
            veAttendee = S.empty,
            veCategories = S.empty,
            veComment = S.empty,
            veContact = S.empty,
            veExDate = S.empty,
            veRStatus = S.empty,
            veRelated = S.empty,
            veResources = S.empty,
            veRDate = S.empty,
            veAlarms = S.empty,
            veOther = S.empty
          })
      )

renderCalendar :: UTCTime -> [ScheduleEvent] -> BL.ByteString
renderCalendar now events =
  let vCal = VCalendar {
    vcProdId = ProdId (TL.pack "-//BeLeap//ku-calendar-crawler//EN") def,
    vcVersion = MinMaxICalVersion
    (makeVersion [2,0])
    (makeVersion [2,0])
    def,
    vcScale = Scale "Gregorian" def,
    vcMethod = Nothing,
    vcOther = S.empty,
    vcTimeZones = M.empty,
    vcEvents = M.fromList (generateIcalEvents now events),
    vcTodos = M.empty,
    vcJournals = M.empty,
    vcFreeBusys = M.empty,
    vcOtherComps = S.empty
  }

  in printICalendar def vCal

