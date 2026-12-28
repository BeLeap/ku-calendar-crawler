{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Monad (unless)
import Data.Default (def)
import Data.Either (isLeft)
import Targets (parseTargets, resolveRequestedTargets)
import Text.XML (parseText_)

assert :: String -> Bool -> IO ()
assert label result = unless result (fail label)

main :: IO ()
main = do
  let document = parseText_ def
        "<html><select id='ignore'><option value='0' data-year='2026' data-term='1'/></select><select id='sCateYear'><option value='1613' data-year='2025' data-term='2'/><option value='1668' data-year='2026' data-term='1'/><option value='1668' data-year='2026' data-term='2'/><option value='2000' data-year='2027' data-term='1'/></select></html>"
      resolved args = parseTargets args >>= resolveRequestedTargets document
  assert "single target" (resolved ["2026", "1"] == Right ([("2026", "1", "1668")], []))
  assert "multiple targets preserve order and resolve each category"
    (resolved ["2025", "2", "2026", "2", "2027", "1"] ==
      Right ([("2025", "2", "1613"), ("2026", "2", "1668"), ("2027", "1", "2000")], []))
  assert "no args" (isLeft (parseTargets []))
  assert "missing term" (isLeft (parseTargets ["2026"]))
  assert "invalid year" (isLeft (parseTargets ["invalid", "1"]))
  assert "invalid term" (isLeft (parseTargets ["2026", "3"]))
  assert "unavailable semester" (isLeft (resolved ["2027", "2"]))
  assert "optional target unavailable preserves required targets"
    (resolved ["2026", "2", "--if-available", "2027", "2"] ==
      Right ([("2026", "2", "1668")], [("2027", "2")]))
  assert "optional target available included"
    (resolved ["2026", "2", "--if-available", "2027", "1"] ==
      Right ([("2026", "2", "1668"), ("2027", "1", "2000")], []))
  assert "empty result rejected" (isLeft (resolved ["--if-available", "2027", "2"]))
  assert "required missing never skipped" (isLeft (resolved ["2027", "2", "--if-available", "2027", "1"]))
  assert "missing optional pair" (isLeft (parseTargets ["--if-available", "2027"]))
  assert "missing selector is error" (isLeft (parseTargets ["--if-available", "2027", "1"] >>= resolveRequestedTargets (parseText_ def "<html/>")))
  putStrLn "All target tests passed"
