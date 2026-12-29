# Property tests

Property tests for the framebuffer port layer, the SDL backend, the layout
arithmetic, and the zones that the live demos share, in the ASDF system `clim3-properties`. FiveAM runs and reports them,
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

    nix develop -c scripts/clean-build                      # warnings of all systems

The script starts a private headless compositor, so no window appears on your
desktop.

On Wayland, the modules `sdl` and `connection` test windows that are shown with
shared memory. Set `CLIM3_SDL_PRESENTATION=renderer` to test the renderer of SDL
instead. `WLR_RENDERER=gles2` has the headless compositor use the graphics
processor.

## Modules

| Module     | What is checked                                                        |
|------------|------------------------------------------------------------------------|
| `runtime`  | what the names for interrupts, waiting and the debugger hook promise on each Lisp |
| `sprawl`   | sizes add up and stay within limits; a `vtree` and an `htree` before and after changes |
| `children` | parents, clients and sprawls after random changes, refused ones included |
| `mailbox`  | order is kept, and only superseded motion and resize events are dropped |
| `calls`    | posted functions are called once, in order, and do not starve the display |
| `timers`   | which timers give an event, and when, with a clock that the test sets  |
| `gestures` | which events match a gesture, and inheritance between gesture tables    |
| `keys`     | the key and button decoders accept anything and lose nothing           |
| `events`   | the parts of the CLX backend that need no display: clicks, buttons, modifiers |
| `render`   | the pixels equal those of a naive reference renderer                   |
| `drawing`  | filled shapes agree with areas computed in rational arithmetic          |
| `color`    | inks, and what painting with them does to the pixels                    |
| `tiles`    | tiles and hatches against copies of the image laid side by side         |
| `image-files` | files made by other encoders, and damaged files, which must signal an error |
| `pixels`   | the pixels of a zone, painted on a color, against the zone on that color |
| `path`     | curves, bounds and containment of paths                                 |
| `stroke`   | strokes agree with distances from the path, dashes with their pattern  |
| `transformation` | laws of composition and inverses, and what happens to paths       |
| `figures`  | figures are as large as their ink, and are where they say               |
| `regions`  | sets of pixels, exact cuts, winding and area, affine images, masks and pointer hits |
| `placement` | texts and rectangles are where their alignment says                     |
| `borders`  | outlines, frames, shadows and labels against a function of the position |
| `tables`   | tables, item lists and the zones of rows against a reference layout    |
| `wrapping` | zones whose height depends on their width, in every layout zone     |
| `scaled`   | scaled zones against exact rational positions: a pixel, and the pointer, belong to the zone at their center |
| `displays` | windows on displays with a scale: their size, their pixels on a screenshot, the pointer |
| `pointer`  | `enter`, `leave` and events agree with a reference path of zones       |
| `sensitivity` | what is highlighted and what a click gives, as the context changes     |
| `presentation-types` | membership and labels against `typep` and a naive evaluator  |
| `syntax`   | objects are read back from their text, prefixes are incomplete, completions |
| `input-contexts` | which request an object answers, and which translators apply     |
| `pointer-documentation` | the application is told once about each change            |
| `pointing` | highlight, documentation and press agree on the zone, against a model |
| `tracking` | each drag has one end and leaves nothing displaced, against a model    |
| `focus`    | which zone has the focus, and which zones are offered a key           |
| `scrolling` | the view, the wheel and dragged bars against a model; scrolling into view |
| `gadgets`  | what buttons and sliders tell the client, and how they look when inactive |
| `choices`  | toggles, radio boxes, check boxes and list boxes against a set of items |
| `cursors`  | the shape of the pointer equals a reference, and is not set twice       |
| `clipboard` | objects and texts that are copied, also by other programs               |
| `ports`    | ports in two threads, one thread for each event loop, finding a port, and destroying one at any time     |
| `session`  | the baton of a port: one thread at a time, also when threads are ended at each step of taking and giving it |
| `stateful` | random sequences of input, resizing, zone changes, closing, connecting |
| `follow`   | the scroll zone of the live demos, against a model                       |
| `command`  | the command loop against a model; its events are functions given in advance |
| `command-table` | names, keystrokes and menus of tables that inherit, against a model |
| `key-processor` | sequences of keystrokes against a model, and disabled commands |
| `application` | running, nesting and leaving applications, and the list of those that run, against a model |
| `listener` | typed commands, evaluation, recovery, packages, inspecting and reusing values, and copying a file listing on a scripted port |
| `windows`  | several windows of an application, their titles, icons and close requests, against a model |
| `frames`   | panes that are moved from one place of a window to another keep the focus and their state; panes and layouts of an application against a model, when its panes are displayed, and the status, title and menu bar |
| `layers`   | floating zones against a naive placement; a window that had menus looks the same as one that never had any |
| `menus`    | what is lit up, open and chosen, by pointer and keys, against a model; every entry can be reached |
| `options`  | option panes against a model: the value, the open menu, and what closes it |
| `presentation-menus` | what the menu of a presentation offers and does, against the reference for translators |
| `dragging` | which presentation accepts one that is dragged onto it, and what that does, against a naive search |
| `modal`    | nothing behind a modal zone reacts, and drags are cancelled; the answers of `notify-user`; the documentation pane |
| `text`     | text is measured the way it is painted, and no ink is clipped            |
| `outlines` | fonts that the test writes, TrueType and CFF, also with random changes, programs and components: no error, no endless loop |
| `fallback` | characters that the font of a style lacks: measured like painted, whatever was shown before; looked for once; Fontconfig that hangs or fails; accents |
| `edit`     | the editing core equals a model that is a string and two indices        |
| `fields`   | text fields against a model, operated by keys, the pointer, the clipboard, text events and updates |
| `editors`  | the same for text editors, and which zones stay when lines change       |
| `text-objects` | parts of a text that stand for objects, against a model, and what the client is told about the selection |
| `typed-input` | typing the answer to a request: a new field with the same contents gives the same, one parse for each key, command lines |
| `input-history` | the answers that an application remembers, and yanking and recalling them, against lists |
| `typed-fields` | typed fields in an application against reading their contents: what the client is told, what an update leaves alone |
| `typein` | a question at the bottom of a window without panes, and output at the top: afterwards everything is as before, every answer can be reached, the next input hides the output |
| `dialogs` | dialogs against a table of the contents of their fields: what is evaluated, marked, asked for and returned; each style shows the same value; afterwards everything is as before |
| `inspect` | snapshots and predicted presses against the Presentations and Dialogs demos on a scripted port |
| `keyboard` | what the pointer can do is done by keys: scrollers with the focus, and the presentation that the keys are for, against models; a hint is a click |
| `transcript` | an output stream makes the lines, characters and pixels of a model    |
| `buffers`  | what the compositor has is not written to, and the last pixels win, against a model |
| `paragraph` | lines, pixels and positions of wrapped text against a naive breaker     |
| `pdf`      | printed pages, rendered by Poppler, against the screen, and their text  |
| `update`   | after an update, every class of zones shows what a new window shows, and state stays with its item |
| `damage`   | only the pixels that can have changed are painted, and they equal those of a complete repaint |
| `text-streams` | where margins, stops and blocks put what is written to a stream, against the same output without them; presentations in the output |
| `select-text` | places in output and the text between them, including nested presentations |
| `wide-values` | a presentation across visual lines compared with plain text; highlighting, clicks, hints and copying |
| `graphs`   | which nodes and edges a graph has, where they are, and its pixels, against a naive layout |
| `moves`    | what a zone says about its place is right for its pixels, so that they can be moved |
| `cover`    | what a solid color hides is not painted, and the pixels equal those of painting everything |
| `runs`     | what a font remembers about a string equals its glyphs one after the other, a part of a text is painted like the whole, and opacities are applied like the formula says |
| `measuring` | texts, words, and characters are as wide, and glyphs have the edges, that the plain way gives, also with kerning; methods of other ports are called; font files are found by name and stay open only for their own font |
| `threads`  | fonts, types and colors that several threads ask for at the same time, beginning with empty tables, against a single thread |
| `limits`   | how much work a change may cause, whatever else is in the window        |
| `marks`    | a window for which only the marked zones are looked at shows what a complete update shows |
| `sdl`      | real windows: the pixels SDL draws, resizing, input order, no leaks    |
| `backends` | faults between the window system and the port: a driver that ends or starts slowly, a window that goes away and comes back, the clipboard, keysyms |
| `connection` | the compositor is killed: applications end, and the driver connects again |

All modules but `sdl`, `connection` and `buffers` use `test-port`, a port without a window system.

The cost `:window` is for properties that open windows. It gives them few trials,
because opening a window takes elapsed time and the time cap only counts CPU time.
The time that the kernel spends for a thread does not count either, because it depends on how
much memory the machine has left.

When more than 1 GB is in use before a property begins, everything that nothing needs any more
is collected first, and a line `PROPERTY-COLLECTION` says how much was in use before and after.
If the second number grows from line to line, something is kept.

Tests of text with characters that FreeFont lacks are inside `with-test-fonts`, from
`test-fonts.lisp`. It replaces the fonts of the machine by two that the tests write.

`defects.lisp` contains deliberate defects, each of which must be caught by a
pinned case in `regressions.lisp`.

Most events of the `sdl` module are written with the same structure offsets that the
driver reads, so these properties cannot detect a wrong offset. The ones about Hyper
and Super use `virtual-keyboard.lisp`, which gives the compositor a keyboard with a
keymap of its own.
