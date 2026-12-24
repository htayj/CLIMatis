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
| `calls`    | posted functions are called once, in order, and do not starve the display |
| `keys`     | the key and button decoders accept anything and lose nothing           |
| `events`   | the parts of the CLX backend that need no display: clicks, buttons      |
| `render`   | the pixels equal those of a naive reference renderer                   |
| `pointer`  | `enter`, `leave` and events agree with a reference path of zones       |
| `sensitivity` | what is highlighted and what a click gives, as the context changes     |
| `focus`    | which zone has the focus, and which zones are offered a key             |
| `stateful` | random sequences of input, resizing, zone changes, closing, connecting |
| `sdl`      | real windows: the pixels SDL draws, resizing, input order, no leaks    |

All modules but `sdl` use `test-port`, a port without a window system.

The cost `:window` is for properties that open windows. It gives them few trials,
because opening a window takes elapsed time and the time cap only counts CPU time.

`defects.lisp` contains deliberate defects, each of which must be caught by a
pinned case in `regressions.lisp`.

The events of the `sdl` module are written with the same structure offsets that the
driver reads, so the module cannot detect a wrong offset.
