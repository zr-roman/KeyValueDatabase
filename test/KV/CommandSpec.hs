module KV.CommandSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import KV.Command
import KV.Types

spec :: Spec
spec = describe "parseCommand" $ do
    it "разбирает все команды" $ do
        parseCommand "GET" ["k"] `shouldBe` Right (Get "k")
        parseCommand "SET" ["k", "v"] `shouldBe` Right (Set "k" "v")
        parseCommand "DEL" ["a", "b"] `shouldBe` Right (Del ("a" :| ["b"]))
        parseCommand "EXISTS" ["a"] `shouldBe` Right (Exists ("a" :| []))
        parseCommand "INCR" ["n"] `shouldBe` Right (Incr "n")

    it "не смотрит на регистр команды, но сохраняет регистр ключа" $
        parseCommand "gEt" ["Key"] `shouldBe` Right (Get "Key")

    for_ wrongArity $ \(name, args) ->
        it ("проверяет число аргументов: " <> show (name, args)) $
            parseCommand name args `shouldBe` Left (WrongArity name)

    it "сообщает о неизвестной команде" $
        parseCommand "Foo" ["x"] `shouldBe` Left (UnknownCommand "Foo")
  where
    wrongArity =
        [ ("get", [])
        , ("get", ["a", "b"])
        , ("set", ["k"])
        , ("set", ["k", "v", "x"])
        , ("del", [])
        , ("exists", [])
        , ("incr", ["a", "b"])
        ]
