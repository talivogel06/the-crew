# The Crew

A web version of The Crew for three players, or for two with Ghost, written in
OCaml. It runs entirely in the browser and shares rooms through Firestore.

## Set up (once)

```sh
opam switch create . ocaml-base-compiler.5.3.0 --no-install
opam install . --deps-only --with-test --locked
eval $(opam env)
```

If packages crash with a segmentation fault on macOS, Xcode's SDK is probably
newer than macOS itself. Delete the switch with `opam switch remove .`, run
this, and then set up again:

```sh
export ac_cv_func_pipe2=no ac_cv_func_dup3=no
```

## Work on it

```sh
dune build --watch       # rebuild whenever a file is saved
python3 dev/server.py    # in another terminal: http://localhost:8000
dune test                # no browser needed, about two minutes
```

The local server keeps rooms in its own memory, so it never touches real games.
To be several players at once, use a different browser or a private window for
each one: tabs in the same browser count as the same player. Only the
local server also offers "Test Alone", where you play every hand yourself.

## Where things are

| Folder  | What it does |
| ------- | ------------ |
| `rules` | The game itself. `Game.apply` takes a room and an action and gives the new room, or the reason it isn't allowed. `task.ml` lists the 104 task cards, each with a function that judges it, `stage.ml` the nine special stages, and `logbook.ml` the paths of the others. `task_piles.ml` and `journey.ml` keep track of the task cards and the two markers. |
| `sync`  | Saves and loads rooms. If two people act at once, the second action is applied again on top of the first. |
| `app`   | The screens. `state.ml` is the model and its updates, `view.ml` the pages, and `text.ml` all the wording. |
| `web`   | Connects `app` to the browser. The database address is in `web/static/index.html`. |
| `test`  | Thousands of random rounds, and simulated players on a slow, unreliable network. |
| `test/expect` | Expect tests: what each player sees, step by step, and how every task is judged. After an intended change, accept the new output with `dune promote`. |

## The database

Rooms are stored in Firestore, part of a Firebase project on the free plan.
`firestore.rules` says who may use it. To move to another project, paste that
file into the Firebase console (Firestore Database > Rules), publish it, and put
the project's ID into the address in `web/static/index.html`.

## Publish

```sh
dune build --profile release
```

The website is these files in `_build/default/web`: `index.html`,
`styles.css`, `main.bc.js` and the drawings (`*.svg`).
