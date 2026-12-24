-- | Превращает список аргументов в команду.
--
-- Модуль не знает, откуда пришли аргументы. Сейчас их даёт REPL,
-- а на этапе 2 их будет давать парсер RESP.
module KV.Command
    ( parseCommand
    ) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as C8
import Data.Char (toLower)
import Data.List.NonEmpty (NonEmpty (..))

import KV.Types

-- | Регистр имени команды не важен, регистр ключей и значений важен.
parseCommand :: ByteString -> [ByteString] -> Either Error Command
parseCommand rawName args = case (name, args) of
    ("get", [k]) -> Right (Get k)
    ("set", [k, v]) -> Right (Set k v)
    ("del", k : ks) -> Right (Del (k :| ks))
    ("exists", k : ks) -> Right (Exists (k :| ks))
    ("incr", [k]) -> Right (Incr k)
    _
        | name `elem` knownCommands -> Left (WrongArity name)
        | otherwise -> Left (UnknownCommand rawName)
  where
    name = C8.map toLower rawName

knownCommands :: [ByteString]
knownCommands = ["get", "set", "del", "exists", "incr"]
