module KV.EngineSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as C8
import Data.Foldable (for_)
import Data.Int (Int64)
import Data.List (mapAccumL)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Hedgehog (annotateShow, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog)

import KV.Engine
import KV.Gen
import KV.Types

-- | Выполняет команды по очереди на пустой базе и собирает ответы.
replies :: [Command] -> [Reply]
replies = snd . mapAccumL (flip apply) emptyDB

spec :: Spec
spec = do
    describe "GET и SET" $ do
        it "отвечает Nil на отсутствующий ключ" $
            replies [Get "k"] `shouldBe` [Nil]

        it "перезаписывает значение" $
            replies [Set "k" "1", Set "k" "2", Get "k"] `shouldBe` [Ok, Ok, Bulk "2"]

        it "отличает пустое значение от отсутствующего" $
            replies [Set "k" "", Get "k"] `shouldBe` [Ok, Bulk ""]

        it "GET возвращает то, что записал SET" $ hedgehog $ do
            db <- forAll genDB
            k <- forAll genKey
            v <- forAll genValue
            let (db', _) = apply (Set k v) db
            snd (apply (Get k) db') === Bulk v

    describe "DEL и EXISTS" $ do
        it "DEL считает только существующие ключи, повторы один раз" $
            replies [Set "a" "1", Set "b" "2", Del ("a" :| ["a", "b", "missing"])]
                `shouldBe` [Ok, Ok, Int 2]

        it "EXISTS считает повторы каждый раз" $
            replies [Set "a" "1", Exists ("a" :| ["a", "missing"])] `shouldBe` [Ok, Int 2]

        it "после DEL ключей нет, остальные не тронуты" $ hedgehog $ do
            db <- forAll genDB
            ks <- forAll $ Gen.nonEmpty (Range.linear 1 4) genKey
            let (db', _) = apply (Del ks) db
            snd (apply (Exists ks) db') === Int 0
            db' === Map.filterWithKey (\k _ -> k `notElem` ks) db

    describe "INCR" $ do
        it "начинает с нуля" $
            replies [Incr "n", Incr "n", Get "n"] `shouldBe` [Int 1, Int 2, Bulk "2"]

        it "работает с отрицательными числами" $
            replies [Set "n" "-1", Incr "n", Get "n"] `shouldBe` [Ok, Int 0, Bulk "0"]

        it "доходит до максимума Int64 и не переполняется" $ do
            let db = Map.singleton "n" (int (maxBound - 1))
                (db', r) = apply (Incr "n") db
            r `shouldBe` Int maxBound
            apply (Incr "n") db' `shouldBe` (db', Err IncrOverflow)

        it "работает с минимумом Int64" $
            snd (apply (Incr "n") (Map.singleton "n" (int minBound)))
                `shouldBe` Int (minBound + 1)

        for_ notIntegers $ \v ->
            it ("отклоняет " <> show v) $ do
                let db = Map.singleton "n" v
                apply (Incr "n") db `shouldBe` (db, Err NotAnInteger)

        it "увеличивает любое число на единицу" $ hedgehog $ do
            n <- forAll $ Gen.int64 (Range.linearFrom 0 minBound (maxBound - 1))
            snd (apply (Incr "n") (Map.singleton "n" (int n))) === Int (n + 1)

    describe "общие свойства" $ do
        it "чтение и ошибки не меняют базу" $ hedgehog $ do
            db <- forAll genDB
            cmd <- forAll genCommand
            let (db', reply) = apply cmd db
            annotateShow reply
            case (cmd, reply) of
                (Get _, _) -> db' === db
                (Exists _, _) -> db' === db
                (_, Err _) -> db' === db
                _ -> pure ()

int :: Int64 -> ByteString
int = C8.pack . show

notIntegers :: [ByteString]
notIntegers =
    [ ""
    , "abc"
    , "1.5"
    , "12x"
    , " 5"
    , "+5"
    , "007"
    , "-0"
    , "9223372036854775808" -- maxBound + 1
    , "-9223372036854775809" -- minBound - 1
    , "100000000000000000000000"
    ]
