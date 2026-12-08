# Installing and running Cooking Mamas

These instructions take you from a fresh download to playing the game. Run
every command from the **project root**: the folder that contains
`dune-project`, `lib/`, `bin/`, and `test/`.

## Supported setup

- **Operating systems:** macOS and Linux (including WSL on Windows).
- **OCaml:** 5.3.0, with dune 3.24 or newer (`dune-project` requires
  `lang dune 3.24`).
- **Tested by the author (Ethan Lee) on:** macOS, OCaml 5.3.0, dune 3.24.2.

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

This runs six OUnit suites and prints `OK` once per suite (six times in
total):

| Suite | What it checks |
| --- | --- |
| `test/test_cooking_mamas.ml` | the shop catalog, upgrades and training, perks, firing and selling, setting prices, and difficulty levels |
| `test/test_state.ml` | the game state: money, menu, staff, rooms, perks, reputation, debt and bankruptcy, saving and loading, and the score |
| `test/test_simulation.ml` | simulating a day: customers and customer types, serving limits, prices, tips, revenue and costs |
| `test/test_integration.ml` | whole games played through the shop and simulation together |
| `test/test_interface.ml` | parsing typed commands, the text the game prints, the SVG pictures, and the high score file |
| `test/test_events.ml` | random events: how often they happen, which one is picked, and what each does to a day |

### Test coverage (optional, needs `bisect_ppx`)

    find . -name '*.coverage' -delete
    BISECT_FILE=$PWD/bisect dune test --instrument-with bisect_ppx --force
    bisect-ppx-report html
    bisect-ppx-report summary --per-file

The `BISECT_FILE=$PWD/bisect` part matters: without it, dune runs the tests in
its build folder and the coverage files never reach the project root, so
`bisect-ppx-report` stops with `no *.coverage files found`. With it, the tests
write `bisect*.coverage` files into the project root, and the summary should end
with a project coverage of about 98%. Open `_coverage/index.html` in a browser
to see which lines the tests reach.

## 5. Play the game

    dune exec bin/main.exe

The game first asks for a difficulty: type `1` (Easy, $250 to start), `2`
(Normal, $100), or `3` (Hard, $40, more random events and more of them bad).
Then you run a restaurant for 15 days. The game simulates each day
automatically and prints a report. Between days the shop opens, and you type
commands at the `>` prompt:

| Command | What it does |
| --- | --- |
| `buy <item>` | buy a recipe, worker, room, or perk from the shop list (names ignore capitalization) |
| `upgrade <recipe>` | upgrade a recipe on your menu |
| `train <number>` | train a worker, using the number shown under "Worker training" |
| `fire <number>` | let a worker go, using the same numbers (no refund) |
| `sell <room or perk>` | sell a room or perk back for half its price |
| `price <dish> <amount>` | set a dish's price, within the range the shop shows |
| `status` | show your restaurant and save a picture of it to `restaurant.svg` |
| `save` | save the game to `cooking_mamas_save.txt` in the current folder |
| `load` | replace the current game with the one in `cooking_mamas_save.txt` |
| `help` | list the commands |
| `next` | end shopping and play the next day |
| `quit` | end the game early |

How the game works:

- **Customers:** how many want to come depends on your menu's popularity and
  your **reputation**. Seats and your staff's speed limit how many you serve;
  everyone else is turned away. Customers come in three kinds: budget
  customers order the cheapest dish and don't tip, regulars order by
  popularity, and food critics order the most expensive dish, tip double, and
  raise or lower your reputation depending on your staff's skill.
- **Reputation** starts at 50 (out of 100). Each day it goes up by 5 if you
  served anyone and down by 1 for every 2 customers turned away. Higher
  reputation brings more customers the next day.
- **Prices:** charging more than a dish's normal price makes it less popular;
  charging less makes it more popular.
- **Tips and perks:** skilled staff earn a tip on every dish. Perks (decor, a
  bigger kitchen, specialist chefs) add tips, speed, or higher prices, for a
  daily upkeep.
- **Random events:** from day 2, some days start with an event: a rush hour,
  a rainy day, a bad review, a health inspection, and more. Some just happen;
  others ask you to choose, and you answer with the number of a choice. The
  last choice never costs money, so you can always answer.
- **Debt:** if you end a day with negative cash, you're in debt. End 3 days in
  a row in debt and the restaurant goes bankrupt, ending the game early.
- **Score:** when the game ends, your score is your cash plus half the shop
  price of everything you own. The best score is kept in
  `cooking_mamas_high_score.txt`, so later games can beat it.

The game writes pictures to the folder you ran it from: `today.svg` after every
day (a picture of that day), `restaurant.svg` when you use `status` or the game
ends, and `profit.svg` at the end (a bar chart of each day's profit). Open them
in any web browser.

**Known limitation:** the save file and high score file are kept in the folder
you run the game from, so run it from the project root each time to find them
again.

## A short example to try

Start the game with `dune exec bin/main.exe` and type `2` for Normal. Day 1
plays immediately, and never has a random event:

    Day 1
    Customers served: 10 of 18
    Turned away: 8
    Guests: 2 budget, 7 regular, 1 food critic
    Revenue: $80
    Tips: $9
    ...
    Net profit: $44
    Cash: $144
    Reputation: 50 (+0)

Customers are random, so your numbers will differ a little: 17 to 19 want to
come, the mix of guests changes, and so do tips, profit (usually $40 to
$50), and reputation. Your single cook always serves 10, and they all pay $8 for Fried
Rice, so revenue is always $80. Then the shop opens. Try these commands in
order:

1. `buy ramen`: Ramen costs $150 and you have less than that, so you should
   see `Not enough money: that costs $150 and you have $144.` (with your
   cash).
2. `price fried rice 99`: too high, so you should see
   `Fried Rice must cost between $3 and $16.`
3. `price fried rice 10`: the shop list now shows
   `Fried Rice: $10 (normally $8, can be $3-$16)`.
4. `save`: you should see `Saved to cooking_mamas_save.txt`.
5. `quit`, then start the game again with `dune exec bin/main.exe` and type
   `1` for Easy. Day 1 of a new Easy game plays.
6. `load`: you should see `Loaded cooking_mamas_save.txt (Normal)`. You're back
   in your saved Normal game before day 2, with your cash from step 1 and
   Fried Rice at $10.
7. `next`: day 2 plays. If a random event asks you to choose, type `1` or `2`.

From here, save up for Ramen and hire a second cook (`buy line cook`) so fewer
customers are turned away. Keep going until day 15 ends to see your score and
whether it's a new high score, then open `profit.svg` in a browser.

## Installation check by a teammate

Colin Park followed these instructions on a fresh clone of the repository and
a fresh opam switch (`cooking-mamas`, created as in step 1).

- **Tester:** Colin Park (cjp277)
- **Operating system:** macOS 26.5.1
- **OCaml version:** The OCaml toplevel, version 5.3.0 (dune 3.24.2,
  opam 2.5.0)
- **Result and fixes made:** Every step worked as written: the switch and
  packages installed, `dune build` printed nothing, `dune test` printed `OK`
  six times, and the example produced each message it describes, including
  loading the Normal save from inside a new Easy game. The one fix was to the
  coverage commands: without `BISECT_FILE=$PWD/bisect`, `bisect-ppx-report`
  found no coverage files, so we added it and the explanation above. With it,
  coverage was 98.5%.
