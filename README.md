Advent of Code 2026
===================

## Setup

Java and sbt can be installed with [mise](https://mise.jdx.dev/), using the versions in `.tool-versions`.

```bash
mise install
```

## Usage

aoc-2026 is an interactive prompt that runs puzzle solutions and fetches puzzle inputs from the Advent of Code website.

### Start the REPL

```bash
sbt ~run
```

Pressing Ctrl-D (or typing `quit`) ends the REPL. If any source files have changed, sbt recompiles them and starts a fresh REPL. Without any changes, sbt waits for one, and from there pressing `r` starts the REPL again straight away, while pressing Enter stops sbt.

Any arguments given to `run` are treated as the REPL's first line of input. The following command runs day 1, part 1 with the example input each time the REPL starts, which is useful while working on a solution:

```bash
sbt "~run 1 1 example"
```

### Run a solution

```
<day> <part> <file>
```

For example:
```
> 1 1 example    # Run day 1, part 1 with example input
> 1 2 input      # Run day 1, part 2 with real input
```

The REPL prints the answer along with how long the solution took to run. Day 0 is a demo that sums the numbers in its input file.

Typing `r` repeats the previous command. The terminal's own history (pressing the up arrow) does not work, because sbt passes input to the REPL without line editing.

### Fetch puzzle inputs

```
> load 1    # Load the puzzle input for day 1
```

Inputs are kept outside the repository, in `~/.local/share/aoc/2026` (or under `$XDG_DATA_HOME` when that is set). Each day has its own directory, and the `<file>` argument names a file in that directory without its `.txt` extension.

```
~/.local/share/aoc/2026/
  day01/
    example.txt
    input.txt
```

Example input(s) can be copied into these files by hand from the puzzle description.

### Fetch puzzle input

First, get your session cookie from the Advent of Code website (inspect cookies in browser dev tools, and copy the `session` value).

Save it to `~/.config/aoc/session` (or under `$XDG_CONFIG_HOME` when that is set):
```bash
mkdir -p ~/.config/aoc
pbpaste > ~/.config/aoc/session
```

The cookie value can also be provided in an `AOC_SESSION` environment variable, provided to the sbt server.

Then fetch the input from the REPL:
```
> load 1    # Downloads input to ~/.local/share/aoc/2026/day01/input.txt
```

An input that has already been downloaded is not fetched again.

### Add a solution

Each day is an object in `src/main/scala/com/adamnfish/aoc/days` that extends `Day`. Each part receives the raw contents of the chosen input file as a `String` and returns the answer as a `String`. New days are registered in the map in `Days.scala`.

### Run tests

```bash
sbt test
```

### Format code

```bash
sbt scalafmtAll
```
