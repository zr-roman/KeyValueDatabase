module Main (main) where

import System.IO (hSetEncoding, stderr, stdout, utf8)
import Test.Hspec

import KV.CommandSpec qualified
import KV.EngineSpec qualified
import KV.ReplSpec qualified

main :: IO ()
main = do
    -- Иначе консоль Windows не с UTF-8 может не вывести названия тестов.
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    hspec $ do
        describe "KV.Command" KV.CommandSpec.spec
        describe "KV.Engine" KV.EngineSpec.spec
        describe "KV.Repl" KV.ReplSpec.spec
