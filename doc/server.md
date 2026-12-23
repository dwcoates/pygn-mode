# Overview

Many features of `pygn-mode` are powered by a Python server using the
[chess](https://pypi.org/project/chess/) library.

The server script `pygn_server.py` targets Python 3 (3.6 or newer).

# Development Mode

When executed by Emacs, the server runs persistently, and accepts single-line
requests on the standard input.

The server also exits when it reaches a normal EOF.  For development purposes,
the server can be driven in single-shot mode at the command line:

```
cat doc/examples/example_request.txt | python pygn_server.py
```

# Server Protocol

## Request Format

Requests to the `pygn_server.py` server are on a single line, terminated by
newline, in the form

```
:version <version> <command> [<options>] -- <payload-type> <payload-data>
```

Note that `<options>` are not required, but a single double-dash `--` is
mandatory.

Example:

```
:version 0.7.0 :pgn-to-board-state -flipped -- :pgn [Event "?"]\n[Site ...
```

### `<version>`

The request `<version>` string must agree between the client and server.  If
the version string does not agree, the server may refuse to respond.

### `<command>`

The request `<command>` determines the action taken by the server.  Commands
always begin with `:`.  Commands known at the time of writing are

 * `:pgn-to-fen` -- render a FEN from a PGN payload
 * `:pgn-to-board` -- render an SVG or text board from a PGN payload
 * `:pgn-to-board-state` -- report the FEN, last move and orientation for the xwidget board
 * `:pgn-to-score` -- render an engine score from a PGN payload
 * `:pgn-to-mainline` -- render the main line from a PGN payload

### `<options>`

`<options>` are CLI-like flags and key-value pairs, with leading dashes on
keys, as accepted by the Python library [argparse](https://docs.python.org/3/library/argparse.html).  Options known at the time
of writing are

 * `:pgn-to-fen`
   - _none_
 * `:pgn-to-board`
   - `-board_format=svg|text` -- the board format, `svg` by default
   - `-pixels=<int>` -- the size of the SVG board, corresponding to Elisp customizable variable `pygn-mode-board-size`
   - `-flipped` -- draw the SVG board from the Black perspective
 * `:pgn-to-board-state`
   - `-flipped` -- report the board as flipped (Black perspective), corresponding to Elisp customizable variable `pygn-mode-board-flipped`
 * `:pgn-to-score`
   - `-engine=<path>` -- path to a UCI engine executable
   - `-depth=<int>` -- depth to which to limit the evaluation
 * `:pgn-to-mainline`
   - _none_

### double-dash separator

A single double-dash `--` before `<payload-type>` is mandatory, even if
`<options>` are not present.

### `<payload-type>`

`<payload-type>` defines the type of the data payload to follow.  It always
begins with `:`.  Request payload types known at the time of writing are

 * command `:pgn-to-fen` -- request `<payload-type>` `:pgn`
 * command `:pgn-to-board` -- request `<payload-type>` `:pgn`
 * command `:pgn-to-board-state` -- request `<payload-type>` `:pgn`
 * command `:pgn-to-score` -- request `<payload-type>` `:pgn`
 * command `:pgn-to-mainline` -- request `<payload-type>` `:pgn`

### `<payload-data>`

 * `<payload-data>` cannot begin with whitespace.
 * Since each request is confined to a single line, it cannot contain newlines.
 * It should not contain the EOF character (control-D).
 * There are otherwise no restrictions.

`<payload-data>` is usually a PGN with newlines escaped to "\n".

## Response Format

Responses from the `pygn_server.py` server are on a single line, terminated by
newline, in the form

```
:version <version> <payload-type> <payload-data>
```

Example:

```
:version 0.5.0 :fen r1bRQ3/ppp3pp/4p3/2b1P1k1/1np1q3/8/PPP3PP/5R1K w - - 0 20
```

### `<version>`

The response `<version>` string must agree between the client and server.  If
the version string does not agree, the client may attempt to restart the
server.

### `<payload-type>`

`<payload-type>` defines the type of the data payload to follow.  It always
begins with `:`.  Response payload types known at the time of writing are

 * `:fen`
 * `:board-svg`
 * `:board-text`
 * `:board-state` -- one-line JSON, `{"fen": ..., "lastMove": ["e2", "e4"] or null, "flipped": false}`
 * `:score`
 * `:san`

### `<payload-data>`

 * `<payload-data>` cannot begin with whitespace.
 * Since each response is confined to a single line, it cannot contain newlines.
 * It should not contain the EOF character (control-D).
 * There are otherwise no restrictions.

## Analysis Mode

Started with `--analysis --config-file PATH`, the server serves the graphical
board's engine analysis instead.  Requests use the same format, but responses
are asynchronous: one request may produce many response lines, and a response
may follow a later request.

Commands:

 * `:analyze -id=<int> -lines=<1..5> -depth=<1..60> -engine=<path> [-threats] -- :fen <FEN>`
   -- stop any running search and search FEN.  Streams one `:analysis` line per
   completed depth, and a last one with `"done": true`.  With `-threats`, a
   second engine searches the null move and streams `"kind": "threat"` lines.
 * `:stop -- :none -` -- stop any running search.
 * `:config-get -- :none -` -- answer the saved board settings as `:config`.
 * `:config-set -- :json <settings>` -- validate and save the settings; answer
   them as `:config`.

Response payload types, each one-line JSON:

 * `:analysis` -- `{"id", "kind": "lines"|"threat", "depth", "targetDepth", "done", "lines", ["reason": "check"]}`,
   each line `{"multipv", "depth", "score": {"text", "cp", "mate"}, "moves": [{"san", "from", "to", "fen"}]}`.
   Scores are from White's point of view.  Every line carries the request's
   `id`, so readers drop updates of a superseded request.
 * `:config` -- `{"analysis", "lines", "depth", "bestMove", "threats"}`.  A
   missing config file means settings were never saved, and the initial
   settings are answered.
 * `:analysis-error` -- `{"id", "message"}` for a bad request or a failed search.

