# wordle

A Wordle solver for the terminal. Enter each guess and the colours the game gave it, and it lists every word still possible, ranked by how much a guess would tell you.

Try it in a browser: [mtelvers.github.io/wordle](https://mtelvers.github.io/wordle/). That is the same OCaml program compiled to JavaScript with js_of_ocaml.

![The full-screen interface after RAISE, with the remaining words ranked by bits](docs/screenshot.png)

## How it works

**Filtering.** A word stays on the list only if guessing it would have produced exactly the colours you saw. So a yellow S in position 4 rules out every word with S in position 4, and repeated letters are handled as the game marks them: guess two Es, see one yellow and one grey, and the answer has exactly one E.

**Ranking.** Each word is scored by the average information its guess would reveal, in bits: the entropy of how the remaining answers would split across the 243 possible colourings. More bits means fewer words left afterwards. A word that repeats a letter usually tests fewer letters, so it usually ranks lower; it is marked either way. When a word that can't be the answer would split the rest clearly better, it is suggested separately. When one word is left, it says so.

Each word also shows the number of words you'd expect to be left after guessing it, and `--rank=left` (Ctrl-L in the interface) ranks by that instead. The two usually agree. Bits rewards a guess that splits the words into many small groups; words left penalises one large group more. After RAISE:yxxxy, DETER makes 36 groups but one of them holds 26 words (4.37 bits, 9.2 left), while OUTER makes 29 more even groups (4.09 bits, 8.7 left).

**Word lists.** `src/answers.txt` is the original game's 2,315 answers; `src/allowed.txt` the 10,657 further words it accepts as guesses. Both are compiled into the program. The NYT now picks answers by hand and has occasionally used a word outside the original list; `--rare` lets any accepted word be the answer.

## Build

```
day10 build .
```

or `dune build` in a switch with `notty-community`, `cmdliner` and `js_of_ocaml` installed. The terminal program is `_build/default/bin/main.exe`, installed as `wordle`.

The build also compiles the browser version and copies it to `docs/wordle.bc.js`, which is committed: GitHub Pages serves `docs/` as [mtelvers.github.io/wordle](https://mtelvers.github.io/wordle/). Commit `docs/wordle.bc.js` whenever the OCaml changes.

The code is split so both front ends share it:

- `src/`: the `wordle` library. `Solver` filters and ranks words; `View` holds the interface's state, draws it with notty and handles keys, all without touching a terminal.
- `bin/`: the terminal program. It reads keys and draws with `Notty_unix`, and parses the command line.
- `js/`: the browser program. It draws into an [xterm.js](https://xtermjs.org) terminal with `Notty.Render`, and decodes its keys with `Notty.Unescape`, so the interface is exactly the terminal one.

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
| Ctrl-L | rank by bits or by fewest words left |
| Esc | quit |

In a browser, which keeps Ctrl-N for itself, use Alt-N, Alt-R and Alt-L (Option on a Mac); they work in a terminal too.

Given guesses, it prints the suggestions instead. Mark each letter `g` (green), `y` (yellow) or anything else (grey):

```
$ wordle raise:xxxyx mason:xxyyx
17 possible answers
  sloth   3.38 bits     1.9 left
  south   3.29 bits     1.9 left
  ...
To narrow it down faster, try cloth (3.73 bits, 1.4 left). It can't be the answer.
```

Options: `--rank=left` ranks by fewest words left, `-n N` shows at most N suggestions, `-r` allows rare words as answers, `-i` opens the interface with the given guesses already on the board.
