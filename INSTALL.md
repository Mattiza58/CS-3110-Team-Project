

# Installation Guide

By Matt:

For a fresh OPAM switch, run from `team-project`:

```bash
opam switch create . ocaml-base-compiler.5.3.0 --no-install
eval $(opam env)
```


Then for the dependencies, from the `team-project` directory, run:

```bash
opam install . --deps-only --with-test
```

This should install all the dependencies needed for the project. `elm_playground` is a major library that is needed for this project. A list of dependencies can also be found in `dune-project`, and otherwise reference `ELM_GUIDE.md` for the playground installation. 

Dependencies:
- `ocaml`(we did not specify a specific version but `dune` must be >= `3.24)`
- `elm_playground 0.3.6`
-  `elm_playground_web 0.3.6`
- `js_of_ocaml`
- `js_of_ocaml-ppx`
- `lwt`
- `lwt_ppx`
- `cohttp`
- `cohttp-lwt-unix`
- `conduit-lwt-unix `
- `uri`
- `ounit2`


## OS Support
Caml League should be able to run on Mac/Windows/Linux locally. But use a modern browser (specifically Chrome) when possible

## Running the Game
To run the game, please reference `WEB_SERVER.md` which has commands for locally hosting the game in the browser and instructions for obtaining required data or assets through `dune`.

**NOTE:**  Game audio might only work on Chrome, with testing on Safari having issues

## Tests
The test suite for the game exists in `test/test_team_project.ml`. To run the tests, it's simply:

```bash
dune test
```

## Trying the Game

Once the game is loaded, you should see a main menu where pressing space starts the game. Try the game out! All the controls are on that main menu. Hopefully, there's another 3110 TA that can play too since it's a 2-player game, but if not *imagine* you are playing against another person (the two players are your hands). The controls for player one are `WAD` for movement and `S` for shooting. Player two is `left arrow`, `up_arrow`, and `right_arrow` for movement and `down_arrow` for shooting. Try to see which player can get the most score in 60 seconds. While playing try pausing or muting audio. By 60 seconds, if a player has a larger score than the other, then that player would win. Otherwise, there should be a draw.