module KV.ReplSpec (spec) where

import Data.ByteString.Char8 qualified as C8
import Data.List (mapAccumL)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog)

import KV.Engine (emptyDB)
import KV.Repl

spec :: Spec
spec = do
    describe "tokenize" $ do
        it "делит по пробелам" $
            tokenize "  SET  k\tv \r" `shouldBe` Right ["SET", "k", "v"]

        it "понимает кавычки, экранирование и пустую строку" $
            tokenize "SET k \"a \\\"b\\\"\\n\\x41\" \"\""
                `shouldBe` Right ["SET", "k", "a \"b\"\nA", ""]

        it "не разрезает кириллицу в UTF-8" $ do
            let word = T.encodeUtf8 (T.pack "Роман")
            tokenize ("SET name " <> word) `shouldBe` Right ["SET", "name", word]

        it "отклоняет незакрытую кавычку и текст сразу после кавычки" $ do
            tokenize "GET \"abc" `shouldBe` Left "unclosed quote"
            tokenize "GET \"abc\"def" `shouldBe` Left "expected a space after closing quote"

        it "читает обратно всё, что вывел quote" $ hedgehog $ do
            args <- forAll $ Gen.list (Range.linear 0 5) (Gen.bytes (Range.linear 0 32))
            tokenize (C8.unwords (map quote args)) === Right args

    describe "evalLine" $
        it "проводит сеанс от начала до конца" $
            session ["SET k \"hello world\"", "GET k", "INCR k", "INCR n", "DEL k n", "GET k", "", "FOO"]
                `shouldBe` [ Just "OK"
                           , Just "\"hello world\""
                           , Just "(error) ERR value is not an integer or out of range"
                           , Just "(integer) 1"
                           , Just "(integer) 2"
                           , Just "(nil)"
                           , Nothing
                           , Just "(error) ERR unknown command 'FOO'"
                           ]
  where
    session = snd . mapAccumL (flip evalLine) emptyDB
