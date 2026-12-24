-- | Генераторы случайных данных для свойств.
module KV.Gen
    ( genKey
    , genValue
    , genCommand
    , genDB
    ) where

import Data.ByteString.Char8 qualified as C8
import Data.Map.Strict qualified as Map
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import KV.Types

-- | Ключей мало, чтобы команды часто попадали в одни и те же.
genKey :: Gen Key
genKey = Gen.element ["a", "b", "c", "d", "e"]

-- | Любые байты или число: на числах интереснее проверять INCR.
genValue :: Gen Value
genValue =
    Gen.choice
        [ Gen.bytes (Range.linear 0 32)
        , C8.pack . show <$> Gen.int (Range.linearFrom 0 (-1000) 1000)
        ]

genCommand :: Gen Command
genCommand =
    Gen.choice
        [ Get <$> genKey
        , Set <$> genKey <*> genValue
        , Del <$> Gen.nonEmpty (Range.linear 1 4) genKey
        , Exists <$> Gen.nonEmpty (Range.linear 1 4) genKey
        , Incr <$> genKey
        ]

genDB :: Gen DB
genDB = Map.fromList <$> Gen.list (Range.linear 0 5) ((,) <$> genKey <*> genValue)
