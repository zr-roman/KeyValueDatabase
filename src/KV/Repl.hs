-- | Интерактивная консоль. Разбор строки и вывод ответа — чистые функции,
-- ввод-вывод есть только в 'runRepl'.
module KV.Repl
    ( runRepl
    , evalLine
    , tokenize
    , renderReply
    , quote
    ) where

import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C8
import Data.Char (chr, digitToInt, intToDigit, isHexDigit, isSpace, ord)
import System.IO (hFlush, isEOF, stdout)

import KV.Command (parseCommand)
import KV.Engine (apply, emptyDB)
import KV.Types

runRepl :: IO ()
runRepl = loop emptyDB
  where
    loop db = do
        C8.putStr "kv> "
        hFlush stdout
        eof <- isEOF
        if eof
            then C8.putStrLn ""
            else do
                line <- C8.getLine
                if C8.strip line `elem` ["exit", "quit"]
                    then pure ()
                    else do
                        let (db', output) = evalLine line db
                        mapM_ C8.putStrLn output
                        loop db'

-- | Выполняет одну строку. Для пустой строки вывода нет.
evalLine :: ByteString -> DB -> (DB, Maybe ByteString)
evalLine line db = case tokenize line of
    Left msg -> (db, Just ("(error) " <> msg))
    Right [] -> (db, Nothing)
    Right (name : args) -> Just . renderReply <$> run name args
  where
    run name args = either (\e -> (db, Err e)) (`apply` db) (parseCommand name args)

-- | Делит строку на аргументы. В двойных кавычках работают
-- @\\n@, @\\r@, @\\t@, @\\"@, @\\\\@ и @\\xHH@.
--
-- Тексты ошибок на английском: литерал 'ByteString' хранит только младший байт
-- каждого символа, и кириллица в нём портится.
tokenize :: ByteString -> Either ByteString [ByteString]
tokenize = go . dropSpaces . C8.unpack
  where
    dropSpaces = dropWhile isAsciiSpace

    go "" = Right []
    go ('"' : cs) = do
        (tok, rest) <- quoted "" cs
        case rest of
            c : _ | not (isAsciiSpace c) -> Left "expected a space after closing quote"
            _ -> (C8.pack tok :) <$> go (dropSpaces rest)
    go cs =
        let (tok, rest) = break isAsciiSpace cs
         in (C8.pack tok :) <$> go (dropSpaces rest)

    quoted acc cs = case cs of
        '"' : rest -> Right (reverse acc, rest)
        '\\' : 'x' : a : b : rest
            | isHexDigit a, isHexDigit b -> quoted (hexByte a b : acc) rest
        '\\' : c : rest -> quoted (unescape c : acc) rest
        c : rest -> quoted (c : acc) rest
        "" -> Left "unclosed quote"

    hexByte a b = chr (digitToInt a `shiftL` 4 .|. digitToInt b)

    unescape c = case c of
        'n' -> '\n'
        'r' -> '\r'
        't' -> '\t'
        _ -> c

-- | 'isSpace' считает пробелом и байт 0xA0, а он встречается внутри
-- символов UTF-8: например, буква «Р» — это 0xD0 0xA0.
isAsciiSpace :: Char -> Bool
isAsciiSpace c = c < '\x80' && isSpace c

-- | Формат вывода такой же, как у @redis-cli@.
renderReply :: Reply -> ByteString
renderReply reply = case reply of
    Ok -> "OK"
    Nil -> "(nil)"
    Bulk v -> quote v
    Int n -> "(integer) " <> C8.pack (show n)
    Err e -> "(error) " <> errorMessage e

-- | Берёт строку в кавычки. Байты вне печатного ASCII выводятся как @\\xHH@,
-- поэтому результат можно вставить обратно в REPL.
quote :: ByteString -> ByteString
quote v = "\"" <> BS.concat (map escape (C8.unpack v)) <> "\""
  where
    escape c = case c of
        '"' -> "\\\""
        '\\' -> "\\\\"
        '\n' -> "\\n"
        '\r' -> "\\r"
        '\t' -> "\\t"
        _
            | c >= ' ' && c <= '~' -> C8.singleton c
            | otherwise ->
                let (hi, lo) = ord c `divMod` 16
                 in C8.pack ['\\', 'x', intToDigit hi, intToDigit lo]
