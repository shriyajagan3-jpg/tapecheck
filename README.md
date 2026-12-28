# Tapecheck

[![CI](https://github.com/shriyajagan3-jpg/tapecheck/actions/workflows/ci.yml/badge.svg)](https://github.com/shriyajagan3-jpg/tapecheck/actions/workflows/ci.yml)

Checks a trading desk's own records against the public tape and explains anything that doesn't match. Written in OCaml, with no dependencies.

The tape is anonymous, so there is no shared ID to join on. A trade has to be recognized by its time, size and price, and one trade can print as two.

```
$ tapecheck check data/desk.csv data/tape.csv
D002  12:21:44.140  GGG   1000 @ 77.62  PRICE OFF: desk is $0.31 lower than print T00673
D010  10:16:40.779  DDD    300 @ 65.46  TIME OFF: print T00184 is 16 seconds away
D027  10:36:14.958  FFF   1000 @ 188.77  TIME OFF: print T00286 is 167 seconds away
60 trades checked, 3 need a look
```

## How it matches

It makes five passes, strongest evidence first. Once a print is used, it can't explain another trade.

1. **Exact:** same size and price, within the time window
2. **Split:** two prints whose sizes add up and whose weighted average price matches
3. **Price off:** same size, price within $1.00
4. **Size off:** same price, different size
5. **Late:** same size and price, but outside the window (up to 5 minutes)

Anything left is **missing**. The limits are in `src/rules.ml`.

## How wide should the time window be?

This is the interesting part. If the window is too narrow, good trades that printed slowly get flagged. If it's too wide, a stranger's print can match by coincidence and hide a real error.

`tapecheck eval` plants known errors in simulated days and grades the matcher on them:

| Window | Errors caught | Right reason | False alarms |
|---:|---:|---:|---:|
| 2s | 99.9% | 61.4% | 60.1% |
| 5s | 99.4% | 72.3% | 28.1% |
| 10s | 98.9% | 78.3% | 8.3% |
| **15s** | **98.2%** | **77.4%** | **2.3%** |
| 20s | 97.1% | 74.2% | 0.8% |
| 30s | 95.7% | 69.1% | 0.1% |
| 60s | 91.0% | 57.5% | 0.0% |
| 120s | 76.7% | 48.5% | 0.0% |

20 simulated days, 300 desk trades a day among 8,000 other prints. "Right reason" means it named the correct kind of error. "False alarms" is the share of good trades that got flagged.

## Limits

- **All the data is simulated.** The delays, sizes and error rates are my assumptions, so these numbers show the trade-off, not how it would do on a real tape.
- It takes the closest match first, which isn't always the best overall assignment.
- It only handles splits into two prints.

## Run it

```bash
brew install ocaml dune        # macOS; on Ubuntu: apt install ocaml ocaml-dune
dune build
dune test
dune exec bin/main.exe -- check data/desk.csv data/tape.csv
dune exec bin/main.exe -- eval
```

`check` exits with 1 if anything needs a look, so it can run in a script.

## Credit

Inspired by the voice trade project in Jane Street's [TDOE intern projects post](https://blog.janestreet.com/tdoe-intern-projects-2026/). This is my own small version, not affiliated with Jane Street.
