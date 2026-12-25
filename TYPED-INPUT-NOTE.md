# Typing instead of clicking: what is on this branch, and what you decide

On master, a program can ask "which person?", and you can only **click** on one. On the branch
`accept-whole-contents` you can also **type** the answer, and whole commands. The code is finished and tested.
It is not merged and not pushed.

## Look at it

    cd /home/taylor/projects/CLIM3-worktrees/accept-whole-contents
    nix develop -c scripts/run clim3-demo "(clim3-demo:demo :start 'clim3-demo-typed-input:typed-input)"

- Type `pay ada.ad`, press Tab, type `700` (too much), Backspace, Return.
- Type `book-leave `, click on a person, type `2026-12-28 to `, click on a day, Return.
- Type only `rem` and Return: it asks for the rest.
- Click on "Set limit": it shows a default, which Return takes.

Pictures and report: `/home/taylor/projects/CLIM3-dossiers/typed-input/variant-b/`

## Accept it, or not

    git merge accept-whole-contents        # in a checkout of master

Run all tests once after that, because master has moved on. Then the text in `CLIM3-Specification/drafts-accept.tex`
goes into the specification, and that file and this note can be deleted.
If you do not want the branch, delete it. Nothing on master depends on it.

## The three choices

They differ in how a programmer teaches the system to read a new kind of thing, such as a date.

**B, on this branch.** The programmer writes a function that reads a *finished* text, and the system calls it on the
whole text after every key. It is like a spelling checker: it looks at the page as it is now, and does not care how it
was written.

- For: the result depends only on what is in the field. Errors show while you type. One field or twenty makes no difference.
- Against: the function runs at every key, also on unfinished text. It must not *do* anything (send, save, count), and a slow
  one would be felt.

**A, as in the old CLIM.** The programmer writes a function that *waits for the next letter*, like someone taking dictation.
If you change something further up, the dictation starts again and is replayed.

- For: old CLIM programs work unchanged, and the function runs about once instead of once per key.
- Against: the replay must reproduce every detail. My version of A had three mistakes of this kind before it passed its
  tests, and each application can add its own.
- Files: `Presentation/typing.lisp` (about 230 lines) would go, and much of `Application/interactor.lisp` (about 550 lines)
  would be rewritten around a text stream that replays, which had 237 lines in the experiment. The pane and the demo would
  stay. The existing functions that read a finished text would still be needed for text without a user, so a type of an
  application would need two functions.
- What you would notice: an error such as `12x` appears after a space or Return and not at once, and an object that you
  click on goes to the end of the text and not to the caret.

**C, an addition to B.** A layer that runs the reading functions of old CLIM programs inside B.

- It costs about 160 lines more, and can be added later without changing B.
- Such a function then also runs at every key. One that waits for the mouse, or draws while it reads, does not work.

**Recommendation: B, and C when there is a program that needs it.** What would change my mind: old CLIM programs that matter to
you and whose reading functions wait, draw, or have effects.

## Changes to files that are already on master

Each is one commit. Without the new pane, an application works as before.

| Commit | What |
|---|---|
| `a1c2e30` | the parser (the code that reads a text) keeps a list of the words it has read |
| `78a0e0d` | a program can ask for a part of an answer |
| `0f4b893` | "wait for the answer" is a function that can be extended |
| `3f99e1d` | keyboard shortcuts still work while a command is half typed |
| `45e3bee` | a typed command can leave out its last arguments |

Everything else is in new files, apart from the lists of files, names and tests.

## Still open

If a program without the new pane asks for something, and nothing on the screen can be clicked, you may see nothing at all. That is
so on master today. Proposal: show the field in a small window on top in that case. It is not built.
