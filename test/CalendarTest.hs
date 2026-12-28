{-# LANGUAGE OverloadedStrings #-}
module Main where

import Calendar (ScheduleEvent(..), parseDocument, renderCalendar)
import Control.Monad (unless)
import Data.Default (def)
import Data.Either (isLeft)
import Data.Time (UTCTime, fromGregorian)
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Text.Lazy as TL
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Text.XML (parseText_)

assert :: String -> Bool -> IO ()
assert label result = unless result (fail label)

main :: IO ()
main = do
  -- A minimal fixture matching the registrar's table structure and dates.
  let document = parseText_ def
        "<html><table><tr><th><span>8월</span></th><td><div class='des dateInfo'>3(월)~25(화)</div><div class='des'><div>휴·복학 신청</div></div></td></tr><tr><th><span>12월</span></th><td><div class='des dateInfo'>30(수)~1.2(토)</div><div class='des'><div>Cross-year</div></div></td></tr><tr><th><span>2월</span></th><td><div class='des dateInfo'>1(월)~24(수)</div><div class='des'><div>휴·복학 신청</div></div></td></tr><tr><td><div class='des dateInfo'>2(화)~4(목)</div><div class='des'><div>Wishlist</div></div></td></tr><tr><td><div class='des dateInfo'>3.2(화)~2(화)</div><div class='des'><div>입학식</div></div></td></tr><tr><td><div class='des dateInfo'>25(목)</div><div class='des'><div>Commencement</div></div></td></tr></table></html>"
      date = fromGregorian
      now = read "2026-12-28 00:00:00 UTC" :: UTCTime
  events <- either fail pure (parseDocument 2026 "2" document)
  let dates = [(start, end) | ScheduleEvent start end _ _ <- events]
  assert "month inheritance, explicit month and term year"
    (dates == [(date 2026 8 3, Just (date 2026 8 25)),
               (date 2026 12 30, Just (date 2027 1 2)),
               (date 2027 2 1, Just (date 2027 2 24)),
               (date 2027 2 2, Just (date 2027 2 4)),
               (date 2027 3 2, Just (date 2027 3 2)),
               (date 2027 2 25, Nothing)])
  let uids = [uid | ScheduleEvent _ _ _ uid <- events]
  assert "unchanged existing UID"
    ("휴·복학 신청|2026|8|Double-3-25|ku-calendar-crawler@beleap.dev" `elem` uids)
  assert "same-title entries have distinct UIDs" (uids !! 0 /= uids !! 2)
  assert "correct March UID" (TL.isInfixOf "|2027|3|Single-2|" (uids !! 4))
  let icsLines = map (BL.filter (/= '\r')) (BL.lines (renderCalendar now (events ++ events)))
      has line = line `elem` icsLines
  assert "duplicate entries by UID collapse but same-title events survive"
    (length (filter (== "BEGIN:VEVENT") icsLines) == 6)
  assert "wishlist inclusive last day" (has "DTSTART;VALUE=DATE:20270202" && has "DTEND;VALUE=DATE:20270205")
  assert "March 2 single-day range" (has "DTSTART;VALUE=DATE:20270302" && has "DTEND;VALUE=DATE:20270303")
  assert "cross-year inclusive last day" (has "DTSTART;VALUE=DATE:20261230" && has "DTEND;VALUE=DATE:20270103")
  let spring = parseText_ def "<html><table><tr><th><span>3월</span></th><td><div class='des dateInfo'>2(화)</div><div class='des'><div>입학식</div></div></td></tr></table></html>"
  springEvents <- either fail pure (parseDocument 2027 "1" spring)
  assert "same-day range and single day share UID across terms"
    (length (filter (== "BEGIN:VEVENT") (map (BL.filter (/= '\r')) (BL.lines (renderCalendar now (events ++ springEvents))))) == 6)
  let bad = parseText_ def "<html><table><tr><th><span>2월</span></th><td><div class='des dateInfo'>30(화)</div><div class='des'><div>Bad</div></div></td></tr></table></html>"
  assert "invalid dates rejected, not clamped" (isLeft (parseDocument 2026 "2" bad))
  liveRows <- TIO.readFile "test/fixtures/2026-2.tsv"
  let fixture = parseText_ def (TL.fromStrict ("<html><table>" <> T.concat (map fixtureRow (T.lines liveRows)) <> "</table></html>"))
  realEvents <- either fail pure (parseDocument 2026 "2" fixture)
  assert "all 43 registrar rows parsed" (length realEvents == 43)
  let realIcs = map (BL.filter (/= '\r')) (BL.lines (renderCalendar now realEvents))
  assert "all 43 registrar rows rendered" (length (filter (== "BEGIN:VEVENT") realIcs) == 43)
  assert "actual registration includes February 24" ("DTEND;VALUE=DATE:20270225" `elem` realIcs)
  assert "actual commencement February 25 and matriculation March 2"
    ("DTSTART;VALUE=DATE:20270225" `elem` realIcs && "DTSTART;VALUE=DATE:20270302" `elem` realIcs)
  putStrLn "All calendar tests passed"

fixtureRow :: T.Text -> T.Text
fixtureRow line = case T.splitOn "\t" line of
  [month, date, title] ->
    "<tr>" <> (if T.null month then "" else "<th><span>" <> month <> "</span></th>") <>
    "<td><div class='des dateInfo'>" <> date <> "</div><div class='des'><div>" <> title <> "</div></div></td></tr>"
  _ -> error "Invalid test fixture row"

