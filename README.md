# The Crew

A three-player web version of The Crew, written in OCaml. It runs entirely in
the browser and shares rooms through Firestore.

The original JavaScript version is still here: `index.html`, `game.js` and
`styles.css` in the top folder. The OCaml version also uses that `styles.css`.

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
dune test                # no browser needed, about 15 seconds
```

The local server keeps rooms in its own memory, so it never touches real games.
To be several players at once, use a different browser or a private window for
each one: tabs in the same browser count as the same player. You can also add
simulated crewmates, or use Local Pass & Play.

## Where things are

| Folder  | What it does |
| ------- | ------------ |
| `rules` | The game itself. `Game.apply` takes a room and an action and gives the new room, or the reason it isn't allowed. |
| `sync`  | Saves and loads rooms. If two people act at once, the second action is applied again on top of the first. |
| `app`   | The screens. `state.ml` is the model and its updates, `view.ml` the pages, and `text.ml` all the wording. |
| `web`   | Connects `app` to the browser. The database address is in `web/static/index.html`. |
| `test`  | Thousands of random rounds, and simulated players on a slow, unreliable network. |

## Publish

```sh
dune build --profile release
```

The website is these four files in `_build/default/web`: `index.html`,
`styles.css`, `app.css` and `main.bc.js`.
