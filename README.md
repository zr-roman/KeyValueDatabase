# kv-store

**English** | [Русский](README.ru.md)

A Redis-like key-value database written in Haskell.
Stage 1 is complete: a pure core and a console. Data is kept in memory only.

## Getting started

You need GHC 9.4 or newer and cabal, both of which can be installed with [GHCup](https://www.haskell.org/ghcup/).

```
cabal update
cabal run kv
cabal test
```

If the Windows console shows garbled characters instead of Cyrillic letters, run `chcp 65001` first.

## Example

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

Commands: `GET`, `SET`, `DEL`, `EXISTS`, `INCR`. To leave, type `exit` or `quit`, or send end of input.

## Modules

| Module | Purpose |
|---|---|
| `KV.Types` | commands, replies, errors |
| `KV.Command` | arguments → command |
| `KV.Engine` | the pure function `apply :: Command -> DB -> (DB, Reply)` |
| `KV.Repl` | console: parses a line and prints the reply |
