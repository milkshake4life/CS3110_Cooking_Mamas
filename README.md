# CS 3110 Project: Cooking Mamas

A restaurant management game in OCaml. You run a restaurant for 15 days,
earning money each day and spending it between days to upgrade recipes,
hire or train workers, buy perks, set prices, and expand the restaurant.
Customers come in three kinds (budget, regular, and food critics), random
events shake up some days, and you pick a difficulty at the start. Your
reputation rises and falls with how many customers you turn away, three days
in a row in debt means bankruptcy, and you can save and load games. The game
ends with a score (your cash plus the value of what you own) and keeps a high
score between games.

## Team

- Ethan G.R. Lee - egl54
- Colin Park - cjp277
- Cassidy Ng - ctn27
- Jeffrey Sun - js3867

## Requirements

- OCaml and opam (set up as in the CS 3110 installation instructions)
- dune
- OUnit2, for the tests

If you don't already have dune and OUnit2, install them with:

    opam install dune ounit2

## Building

From the project's root folder (the one containing `dune-project`):

    dune build

## Running the tests

    dune test

This runs six test suites:

- `test/test_cooking_mamas.ml`: the shop catalog, upgrades, perks, firing
  and selling, prices, and difficulty
- `test/test_state.ml`: the game state, and buying, upgrading, and training
  through the shop
- `test/test_simulation.ml`: simulating one day of business
- `test/test_integration.ml`: whole games played through the shop and
  simulation together
- `test/test_interface.ml`: typed commands, printed text, SVG pictures, and
  the high score
- `test/test_events.ml`: random events and how they change a day

Each suite prints `OK` when all of its tests pass.

## Running the game

    dune exec bin/main.exe

See `INSTALL.md` for full setup instructions, the shop commands, and a short
example to try.

## Project layout

- `lib/state.ml(i)`: core types (recipes, workers, rooms, perks), the game
  state, difficulty, reputation, debt and bankruptcy, and saving/loading
- `lib/shop.ml(i)`: the shop catalog, starting setup, difficulty, purchases,
  firing and selling, prices, and the final score
- `lib/simulation.ml(i)`: simulating one day of business, including customer
  types and prices
- `lib/events.ml(i)`: random events and their effects
- `lib/high_score.ml(i)`: keeping the best score in a file
- `lib/command.ml(i)`: parsing what the player types at the shop prompt
- `lib/ui.ml(i)`: text shown in the terminal (reports, shop, status)
- `lib/svg.ml(i)`: SVG pictures of each day, the restaurant, and daily profits
- `bin/main.ml`: the 15-day game loop and terminal input
- `test/`: OUnit test suites