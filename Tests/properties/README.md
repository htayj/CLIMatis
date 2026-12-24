# Property tests

Property tests for the framebuffer port layer, the SDL backend, and the layout
arithmetic, in the ASDF system `clim3-properties`. FiveAM runs and reports them,
check-it generates and shrinks, and `harness.lisp` owns seeds, sizes, replay and
error trapping. The harness comes from the property tests of the McCLIM fork, and
the rules for writing properties and generators given there apply here too.

## Running

    nix develop -c scripts/properties                       # quick budget
    nix develop -c scripts/properties --deep
    nix develop -c scripts/properties --suite render        # one module
    nix develop -c scripts/properties --planted             # check the tests
    nix develop -c scripts/properties --replay NAME:SEED:TRIAL:SIZE
    nix develop -c scripts/properties --no-display          # skip the sdl module

The script starts a private headless compositor, so no window appears on your
desktop.

## Modules

| Module     | What is checked                                                        |
|------------|------------------------------------------------------------------------|
| `sprawl`   | sizes add up and stay within limits; a `vtree` before and after changes |
| `mailbox`  | order is kept, and only superseded motion and resize events are dropped |
| `keys`     | the key and button decoders accept anything and lose nothing           |
| `render`   | the pixels equal those of a naive reference renderer                   |
| `drawing`  | filled shapes agree with areas computed in rational arithmetic          |
| `color`    | inks, and what painting with them does to the pixels                    |
| `path`     | curves, bounds and containment of paths                                 |
| `stroke`   | strokes agree with distances from the path, dashes with their pattern  |
| `transformation` | laws of composition and inverses, and what happens to paths       |
| `figures`  | figures are as large as their ink, and are where they say               |
| `pointer`  | `enter` and `leave` alternate and agree with a reference hit test      |
| `stateful` | random sequences of input, resizing, zone changes, closing, connecting |
| `sdl`      | real windows: the pixels SDL draws, resizing, input order, no leaks    |

All modules but `sdl` use `test-port`, a port without a window system.

The cost `:window` is for properties that open windows. It gives them few trials,
because opening a window takes elapsed time and the time cap only counts CPU time.

`defects.lisp` contains deliberate defects, each of which must be caught by a
pinned case in `regressions.lisp`.

The events of the `sdl` module are written with the same structure offsets that the
driver reads, so the module cannot detect a wrong offset.
