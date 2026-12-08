# Installing and running Cooking Mamas

These instructions take you from a fresh download to playing the game. Run
every command from the **project root**: the folder that contains
`dune-project`, `lib/`, `bin/`, and `test/`.

## Supported setup

- **Operating systems:** macOS and Linux (including WSL on Windows).
- **OCaml:** 5.3.0, with dune 3.24 or newer (`dune-project` requires
  `lang dune 3.24`).
- **Tested by the author on:** macOS, OCaml 5.3.0, dune 3.24.
  <!-- Ethan: replace with the output of `ocaml -version` and
  `dune --version` on your machine before submitting. -->

The game runs entirely in the terminal and needs no system packages beyond
what opam installs. It has no data files and uses no external services.

## 1. Create a fresh opam switch

If you don't have opam yet, install it first by following the CS 3110
installation instructions (https://cs3110.github.io/textbook/chapters/preface/install.html).
Then, from the project root:

    opam switch create cooking-mamas ocaml-base-compiler.5.3.0
    eval $(opam env --switch=cooking-mamas)

Creating a switch compiles OCaml, so it can take several minutes.

## 2. Install the OCaml packages

    opam install dune ounit2

To also measure test coverage (optional), install Bisect:

    opam install bisect_ppx

## 3. Build

    dune build

This should finish with no output.

## 4. Run the tests

    dune test

This runs five OUnit suites and prints `OK` once per suite (five times in
total):

| Suite | What it checks |
| --- | --- |
| `test/test_cooking_mamas.ml` | the shop catalog, item lookup, recipe upgrades and worker training |
| `test/test_state.ml` | the game state: money, menu, staff, rooms, days, and error messages |
| `test/test_simulation.ml` | simulating a day: customers, serving limits, revenue and costs |
| `test/test_integration.ml` | whole games played through the shop and simulation together |
| `test/test_interface.ml` | parsing typed commands, the text the game prints, and the SVG pictures |

### Test coverage (optional, needs `bisect_ppx`)

    find . -name '*.coverage' -delete
    dune test --instrument-with bisect_ppx --force
    bisect-ppx-report html
    bisect-ppx-report summary --per-file

Open `_coverage/index.html` in a browser to see which lines the tests reach.

## 5. Play the game

    dune exec bin/main.exe

You run a restaurant for 15 days. The game simulates each day automatically
and prints a report. Between days the shop opens, and you type commands at the
`>` prompt:

| Command | What it does |
| --- | --- |
| `buy <item>` | buy a recipe, worker, or room from the shop list (names ignore capitalization) |
| `upgrade <recipe>` | upgrade a recipe on your menu |
| `train <number>` | train a worker, using the number shown under "Worker training" |
| `status` | show your restaurant and save a picture of it to `restaurant.svg` |
| `save` | save the game to `cooking_mamas_save.txt` in the current folder |
| `load` | replace the current game with the one in `cooking_mamas_save.txt` |
| `help` | list the commands |
| `next` | end shopping and play the next day |
| `quit` | end the game early |

How the game works:

- **Customers:** how many want to come depends on your menu's popularity and
  your **reputation**. Seats and your staff's speed limit how many you serve;
  everyone else is turned away.
- **Reputation** starts at 50 (out of 100). Each day it goes up by 5 if you
  served anyone and down by 1 for every 2 customers turned away. Higher
  reputation brings more customers the next day.
- **Tips:** skilled staff earn a tip on every dish.
- **Debt:** if you end a day with negative cash, you're in debt. End 3 days in
  a row in debt and the restaurant goes bankrupt, ending the game early.
- **Score:** when the game ends, your score is your cash plus half the shop
  price of everything you own.

When the game ends, it prints your final cash, the value of what you own, your
score, and your reputation. It also writes two pictures to the folder you ran
it from: `restaurant.svg` (your restaurant) and `profit.svg` (a bar chart of
each day's profit). Open them in any web browser.

## A short example to try

Start the game with `dune exec bin/main.exe`. Day 1 plays immediately:

    Day 1
    Customers served: 10 of 18
    Turned away: 8
    Revenue: $80
    Tips: $10
    ...
    Net profit: $45
    Cash: $145
    Reputation: 51 (+1)

The number of customers who want to come varies a little each day, so you may
see 17 to 19 of them, 7 to 9 turned away, and reputation 51 or 52. Your single
cook can only serve 10, so the money is always the same. Then the shop opens.
Try these commands in order:

1. `buy ramen`: you have $145 and Ramen costs $150, so you should see
   `Not enough money: that costs $150 and you have $145.`
2. `next`: day 2 plays and you earn another $45, for $190.
3. `buy ramen`: this time it works and you have $40 left. Ramen now appears
   under "Recipe upgrades".
4. `status`: shows Fried Rice and Ramen on the menu and writes
   `restaurant.svg`.
5. `next`: day 3 plays. With two dishes, more customers want to come than you
   have seats, so 20 arrive and your cook serves 10 of them. Some now order
   Ramen, so net profit rises from $45 to $57. But almost 30 customers were
   turned away, so reputation drops by about 9.
6. `save`, then `quit`. Start the game again with `dune exec bin/main.exe`
   (it starts a new game on day 1), then type `load`: you're back before
   day 4 with $97 and Ramen on the menu.

From here, hire a second cook (`buy line cook`) so fewer customers are turned
away and reputation recovers, then a `Patio` once seats run out. Keep going
until day 15 ends, then open `profit.svg` in a browser to see your profit for
each day.

## Installation check by a teammate

<!-- Fill in after a teammate other than the author follows these
instructions on a fresh clone and a fresh opam switch. -->

- **Tester:** _name_
- **Operating system:** _e.g. macOS 15.1 / Ubuntu 24.04 / Windows 11 + WSL_
- **OCaml version:** _output of `ocaml -version`_
- **Result and fixes made:** _what worked, and anything you had to change in
  these instructions_
