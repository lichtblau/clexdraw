# Clexdraw

Clexdraw is a Common Lisp [CLUIM](https://github.com/bluelisp/cluim) application for creating and
editing local [Excalidraw](https://github.com/excalidraw/excalidraw) drawings.

It supports PNG and SVG exports.

![demo window](asdf.png)

## Running in a Lisp image

Using SBCL or CCL, assuming quicklisp and cluim installed:

```
$ sbcl
(ql:quickload "clexdraw")
(clexdraw:start)
```

Note that cluim uses [barium](https://www.cliki.net/barium) which has native dependencies, cairo and
pango.

## Running in devbox

There's a devbox to provide all native dependencies (but ASDF dependencies, cluim etc still need to
be installed already):

```
$ devbox shell
(devbox) $ sbcl
...
```

## Build a core file

`sbcl --script scripts/dump-clexdraw.lisp` or `devbox run dump` writes `build/clexdraw` and `build/libbarium-ext.so`.

Run `./build/clexdraw` (if using devbox for the build, run the generated program also within the same devbox).

## As a docker image

First build the executable as listed above using `devbox run dump`. Then build a dockerfile with the
same native dependencies that embeds the previously generated binary:

```sh
devbox run dump
docker build -t clexdraw --load .
./run-docker
```

The Dockerfile installs the pinned Devbox packages and copies `build/clexdraw` and
`build/libbarium-ext.so`.  The image launches Clexdraw by default.
