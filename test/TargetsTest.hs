{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Monad (unless)
import Data.Default (def)
import Data.Either (isLeft)
import Targets (parseTargets, resolveTargets, usage)
import Text.XML (parseText_)

assert :: String -> Bool -> IO ()
assert label result = unless result (fail label)

main :: IO ()
main = do
  let document = parseText_ def
        "<html><select id='ignore'><option value='0' data-year='2026' data-term='1'/></select><select id='sCateYear'><option value='1613' data-year='2025' data-term='1'/><option value='1613' data-year='2025' data-term='2'/><option value='1668' data-year='2026' data-term='1'/><option value='1668' data-year='2026' data-term='2'/></select></html>"
      resolved args = parseTargets args >>= resolveTargets document
  assert "single target" (resolved ["2026", "1"] == Right [("2026", "1", "1668")])
  assert "multiple targets preserve order and resolve each category"
    (resolved ["2025", "1", "2025", "2", "2026", "1", "2026", "2"] ==
      Right [("2025", "1", "1613"), ("2025", "2", "1613"), ("2026", "1", "1668"), ("2026", "2", "1668")])
  assert "no args" (isLeft (parseTargets []))
  assert "missing term" (isLeft (parseTargets ["2026"]))
  assert "invalid year" (isLeft (parseTargets ["invalid", "1"]))
  assert "invalid term" (isLeft (parseTargets ["2026", "3"]))
  assert "unavailable semester" (isLeft (resolved ["2027", "2"]))
  assert "unavailable semester cannot be silently skipped" (isLeft (resolved ["2026", "2", "2027", "1"]))
  assert "unknown flag" (isLeft (parseTargets ["--unknown", "2026", "1"]))
  assert "missing selector" (isLeft (parseTargets ["2026", "1"] >>= resolveTargets (parseText_ def "<html/>")))
  assert "usage uses program name" (usage "example" == "Usage: example YEAR TERM [YEAR TERM ...] (TERM: 1 or 2)")
  putStrLn "All target tests passed"
