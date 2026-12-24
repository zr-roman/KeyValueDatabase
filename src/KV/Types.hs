-- | Основные типы: команды, ответы и ошибки.
module KV.Types
    ( Key
    , Value
    , DB
    , Command (..)
    , Reply (..)
    , Error (..)
    , errorMessage
    ) where

import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)

type Key = ByteString

type Value = ByteString

type DB = Map Key Value

data Command
    = Get Key
    | Set Key Value
    | Del (NonEmpty Key)
    | Exists (NonEmpty Key)
    | Incr Key
    deriving (Eq, Show)

-- | Варианты совпадают с типами ответов RESP2, поэтому на этапе 2
-- их останется только закодировать в байты.
data Reply
    = Ok
    | Nil
    | Bulk Value
    | Int Int64
    | Err Error
    deriving (Eq, Show)

data Error
    = UnknownCommand ByteString
    | -- | Имя команды в нижнем регистре.
      WrongArity ByteString
    | NotAnInteger
    | IncrOverflow
    deriving (Eq, Show)

-- | Тексты ошибок такие же, как у Redis.
errorMessage :: Error -> ByteString
errorMessage err = case err of
    UnknownCommand name -> "ERR unknown command '" <> name <> "'"
    WrongArity name -> "ERR wrong number of arguments for '" <> name <> "' command"
    NotAnInteger -> "ERR value is not an integer or out of range"
    IncrOverflow -> "ERR increment or decrement would overflow"
