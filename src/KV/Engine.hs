-- | Чистая логика базы: ни ввода-вывода, ни STM.
module KV.Engine
    ( emptyDB
    , apply
    ) where

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C8
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map

import KV.Types

emptyDB :: DB
emptyDB = Map.empty

-- | Выполняет команду. Если ответ — ошибка, база не меняется.
apply :: Command -> DB -> (DB, Reply)
apply cmd db = case cmd of
    Get k -> (db, maybe Nil Bulk (Map.lookup k db))
    Set k v -> (Map.insert k v db, Ok)
    Del ks -> del ks db
    Exists ks -> (db, Int (count (`Map.member` db) ks))
    Incr k -> incr k db

-- | Отвечает, сколько ключей удалено на самом деле.
-- Повторный ключ в одной команде считается один раз.
del :: NonEmpty Key -> DB -> (DB, Reply)
del ks db = (db', Int (fromIntegral (Map.size db - Map.size db')))
  where
    db' = foldr Map.delete db ks

-- | Отсутствующий ключ считается нулём.
incr :: Key -> DB -> (DB, Reply)
incr k db = case maybe (Just 0) parseInt64 (Map.lookup k db) of
    Nothing -> (db, Err NotAnInteger)
    Just n
        | n == maxBound -> (db, Err IncrOverflow)
        | otherwise ->
            let n' = n + 1
             in (Map.insert k (renderInt64 n') db, Int n')

-- | Принимает только каноничную запись, как Redis:
-- @"007"@, @"+5"@, @"-0"@ и @" 5"@ числами не считаются.
parseInt64 :: Value -> Maybe Int64
parseInt64 v
    | BS.length v > 20 = Nothing -- длиннее, чем minBound
    | otherwise = case C8.readInteger v of
        Just (n, "")
            | n >= toInteger (minBound :: Int64)
            , n <= toInteger (maxBound :: Int64)
            , let n' = fromInteger n
            , renderInt64 n' == v ->
                Just n'
        _ -> Nothing

renderInt64 :: Int64 -> Value
renderInt64 = C8.pack . show

count :: (a -> Bool) -> NonEmpty a -> Int64
count p = fromIntegral . length . NE.filter p
