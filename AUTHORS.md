# Authors

- Ethan G.R. Lee (egl54)
- Colin Park (cjp277)
- Cassidy Ng (ctn27)
- Jeffrey Sun (js3867)

## Acknowledgements

AI assistance: Parts of `lib/state.ml`, `lib/state.mli`, the purchase
functions in `lib/shop.ml` and `lib/shop.mli` (`new_game`, `buy`, `upgrade`,
`train`), `test/test_state.ml`, `test/test_integration.ml`, and the first
draft of `INSTALL.md` were written with help from Claude
(Anthropic). Ethan Lee reviewed this work, checked the tests' expected values
by hand (the working is in the test comments), ran the `INSTALL.md` example to
confirm its output, and is responsible for it.

Parts of `lib/simulation.ml`, `lib/simulation.mli`, and
`test/test_simulation.ml` were written with help from Gemini (Google).
Cassidy Ng reviewed this code, verified the simulation formulas and test
values by hand, and is responsible for it.

Balance and review fixes (December 7), written with help from Claude
(Anthropic) and reviewed by Ethan Lee, with each area's owner asked to review
the changes to their files: the demand, tip, and randomness changes in
`lib/simulation.ml(i)`; the price changes in `lib/shop.ml`; the new
`lib/command.ml(i)` and its use in `bin/main.ml`; the tips line in `lib/ui.ml`;
and `test/test_interface.ml` plus updated expected values in the existing test
files. The new prices came from simulating many 15-day strategies in a small
Python model of the game.
