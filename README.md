# wordle

A Wordle solver for the terminal. Enter each guess and the colours the game gave it, and it lists every word still possible, ranked by how much a guess would tell you.

## How it works

**Filtering.** A word stays on the list only if guessing it would have produced exactly the colours you saw. So a yellow S in position 4 rules out every word with S in position 4, and repeated letters are handled as the game marks them: guess two Es, see one yellow and one grey, and the answer has exactly one E.

**Ranking.** Each word is scored by the average information its guess would reveal, in bits: the entropy of how the remaining answers would split across the 243 possible colourings. More bits means fewer words left afterwards. A word that repeats a letter tests fewer letters, so it ranks lower and is marked. When a word that can't be the answer would split the rest clearly better, it is suggested separately. When one word is left, it says so.

**Word lists.** `bin/answers.txt` is the original game's 2,315 answers; `bin/allowed.txt` the 10,657 further words it accepts as guesses. Both are compiled into the binary. The NYT now picks answers by hand and has occasionally used a word outside the original list; `--rare` lets any accepted word be the answer.

## Build

```
day10 build .
```

or `dune build` in a switch with `notty-community` and `cmdliner` installed. The binary is `_build/default/bin/main.exe`, installed as `wordle`.

## Use

With no arguments, `wordle` opens a full-screen interface:

| Key | Action |
|---|---|
| letters, Enter | type a guess and add it (its tiles start grey) |
| Space | change the tile under the cursor: grey, yellow, green |
| ← → ↑ ↓ | move between tiles and earlier guesses |
| 1–5 | change tile N of the current guess |
| Tab | fill in the next suggestion |
| Delete | remove the guess under the cursor |
| Ctrl-N | new game |
| Ctrl-R | allow rare words as answers |
| Esc | quit |

Given guesses, it prints the suggestions instead. Mark each letter `g` (green), `y` (yellow) or anything else (grey):

```
$ wordle raise:xxxyx mason:xxyyx
17 possible answers
  sloth   3.38 bits
  south   3.29 bits
  ...
To narrow it down faster, try cloth (3.73 bits). It can't be the answer.
```

Options: `-n N` shows at most N suggestions, `-r` allows rare words as answers, `-i` opens the interface with the given guesses already on the board.
