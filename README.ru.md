# kv-store

[English](README.md) | **Русский**

Key-value база данных на Haskell в духе Redis.
Сейчас готов этап 1: чистое ядро и консоль. Данные живут только в памяти.

## Запуск

Нужны GHC 9.4 или новее и cabal, их ставит [GHCup](https://www.haskell.org/ghcup/).

```
cabal update
cabal run kv
cabal test
```

Если в консоли Windows вместо русских букв видны лишние символы, сначала выполните `chcp 65001`.

## Пример

```
kv> SET name "hello world"
OK
kv> GET name
"hello world"
kv> INCR visits
(integer) 1
kv> DEL name visits
(integer) 2
kv> GET name
(nil)
```

Команды: `GET`, `SET`, `DEL`, `EXISTS`, `INCR`. Выход: `exit`, `quit` или конец ввода.

## Модули

| Модуль | Что делает |
|---|---|
| `KV.Types` | команды, ответы, ошибки |
| `KV.Command` | аргументы → команда |
| `KV.Engine` | чистая функция `apply :: Command -> DB -> (DB, Reply)` |
| `KV.Repl` | консоль: разбор строки и вывод ответа |
