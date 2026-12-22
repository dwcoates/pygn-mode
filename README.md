<a href="/doc/images/gallery.md">
    <img src="/doc/images/pygn-mode-xwidget-board.jpg" width=300 align="right"/>
</a>

[![Build Status](https://github.com/dwcoates/pygn-mode/workflows/CI/badge.svg)](https://github.com/dwcoates/pygn-mode/actions)

# Overview

An Emacs major-mode for chess PGN files, powered by Python.

 * [Quickstart](#quickstart)
 * [pygn-mode](#pygn-mode)
 * [Interactive Commands](#interactive-commands)
 * [Minor Mode](#minor-mode)
 * [Prior Art](#prior-art)
 * [License](#license)
 * [Compatibility and Requirements](#compatibility-and-requirements)

## Quickstart

```elisp
;; maybe
;; (eval-after-load "pygn-mode"
;;   (define-key pygn-mode-map (kbd "C-c C-n") 'pygn-mode-next-game)
;;   (define-key pygn-mode-map (kbd "C-c C-p") 'pygn-mode-previous-game)
;;   (define-key pygn-mode-map (kbd "M-f")     'pygn-mode-next-move)
;;   (define-key pygn-mode-map (kbd "M-b")     'pygn-mode-previous-move)
;;   (define-key pygn-mode-map (kbd "C-c SPC") 'pygn-mode-display-board-at-pos)
;;   (define-key pygn-mode-map (kbd "C-h $")   'pygn-mode-describe-annotation-at-pos))

;; or maybe
;; (eval-after-load "pygn-mode"
;;   (define-key pygn-mode-map (kbd "C-c C-n") 'pygn-mode-next-game)
;;   (define-key pygn-mode-map (kbd "C-c C-p") 'pygn-mode-previous-game)
;;   (define-key pygn-mode-map (kbd "M-f")     'pygn-mode-next-move-follow-board)
;;   (define-key pygn-mode-map (kbd "M-b")     'pygn-mode-previous-move-follow-board)
;;   (define-key pygn-mode-map (kbd "C-c SPC") 'pygn-mode-display-board-at-pos)
;;   (define-key pygn-mode-map (kbd "C-h $")   'pygn-mode-describe-annotation-at-pos))

(require 'pygn-mode)
```

<kbd>M-x</kbd> `pygn-mode-run-diagnostic`

## pygn-mode

Provides

 * syntax highlighting via [tree-sitter](https://github.com/emacs-tree-sitter), including highlighting of bracketed
   `{comments}` and parenthesized `(variations)`.
 * customizable faces
 * navigation and selection commands
 * computation of FEN at point (using the [chess](https://pypi.org/project/chess/) library)
 * computation and display of board at point: an interactive board in an xwidget-webkit buffer, an SVG image where Emacs has no xwidgets, or a text board in a non-graphical Emacs (using [chess](https://pypi.org/project/chess/))
 * evaluation of board at point (requires [uci-mode](https://github.com/dwcoates/uci-mode))

## Interactive Commands

No keys are bound by default.  Consider binding keys in an `eval-after-load`
form.

Default mouse bindings are provided:

 * <kbd>mouse-2</kbd> — `pygn-mode-mouse-display-variation-board`

In English, clicking the middle mouse button on a move in Emacs displays a
board computed after that move was made.

In addition, the mouse wheel (buttons 4/5) is bound to `pygn-mode-next-move`
and `pygn-mode-previous-move` when hovering over the `PyGN` lighter in the
modeline.

### Game Navigation Commands

A PGN file may contain multiple concatenated games.  Navigation commands
depend on the convention of each game starting with an `[Event "?"]` tagpair.
(The value is ignored).

Next-game and previous-game commands accept a positive numeric prefix argument.

 * `pygn-mode-next-game`
 * `pygn-mode-previous-game`
 * `pygn-mode-ivy-jump-to-game-by-any-header`
 * `pygn-mode-ivy-jump-to-game-by-fen`

### Move Navigation Commands

Move navigation commands navigate only among the _actual_ played moves of the
chess game.  If the point is within a bracketed comment or a parenthesized
variation, the point will leave the comment or variation in search of a player
move.  This will happen even if the point is looking at a notional move
within the comment or variation.  Similarly, the point will advance over
intervening comments and variations when advancing moves.

Move navigation commands treat move numbers as whitespace.  If the point is
on the move number for a move, it is considered to be on that move.  Move
numbers will be skipped over whenever possible by move navigation.

 * `pygn-mode-next-move` — suggested binding <kbd>M-f</kbd>
 * `pygn-mode-previous-move` — suggested binding <kbd>M-b</kbd>

### Selection Commands

Like game navigation commands, game selection commands depend on the convention
of each game starting with an `[Event "?"]` tagpair.

 * `pygn-mode-select-game`

### FEN Commands

 * `pygn-mode-echo-fen-at-pos` — echo FEN, optionally copying to clipboard
 * `pygn-mode-display-fen-at-pos` — display FEN in another buffer
 * `pygn-mode-display-variation-fen-at-pos` — display FEN, respecting variations

### Annotation Symbol Commands

 * `pygn-mode-describe-annotation-at-pos` — echo description of annotation symbol, optionally copying to clipboard
 * `pygn-mode-ivy-insert-annotation` — insert an annotation interactively

### Game Commands

 * `pygn-mode-insert-game` — insert a new, empty game

### Board Commands

 * `pygn-mode-display-board-at-pos` — display board in another buffer (format automatic); with a prefix argument, save an SVG image to a file
 * `pygn-mode-display-gui-board-at-pos` — display the graphical board, xwidget or SVG per `pygn-mode-board-use-xwidget`
 * `pygn-mode-display-xwidget-board-at-pos` — display the xwidget board, or signal an error without xwidgets
 * `pygn-mode-display-svg-board-at-pos` — display the SVG board
 * `pygn-mode-display-text-board-at-pos` — display text board in another buffer
 * `pygn-mode-flip-board` — flip the board to the other player's perspective
 * `pygn-mode-display-variation-board-at-pos` — display board, respecting variations
 * `pygn-mode-previous-move-follow-board` — advance to next move and display board
 * `pygn-mode-next-move-follow-board` — move point to previous move and display board

### Line Commands

 * `pygn-mode-display-line-at-pos` — display SAN line in another buffer
 * `pygn-mode-display-variation-line-at-pos` — display SAN line, respecting variations

### Engine Commands

 * `pygn-mode-engine-go-depth` — display depth-limited engine evaluation in another buffer
 * `pygn-mode-engine-go-time` — display time-limited engine evaluation in another buffer
 * `pygn-mode-engine-go-searchmoves` — display engine evaluation on the current move in another buffer

### Window-management Commands

 * `pygn-mode-triple-window-layout-bottom` — arrange windows for engine evaluation
 * `pygn-mode-triple-window-layout-right` — arrange windows for engine evaluation

### Engine Commands

 * `pygn-mode-display-score-at-pos` — display engine evaluation corresponding to the position of the point

## Engine Analysis on the Board

The interactive board is used when Emacs is graphical and built with xwidgets.
The keys you bind in `pygn-mode-map` to the move, game and flip commands also
work while the interactive board's own window is selected.  Elsewhere the
graphical board is an SVG image.  To always use the SVG image:

```elisp
(setq pygn-mode-board-use-xwidget nil)
```

Left of the interactive board is the list of games in the PGN file being
viewed; click one to jump to it.  Right of the board, the analysis panel takes
the remaining width:

 * **Engine** switch: streams engine lines for the shown position, updating at each depth
 * **Best move**: an arrow for the first move of the top line
 * **Threats**: what the opponent would play if it were their move, as an arrow and a line
 * **Lines** and **Depth**: how many lines (1–5) and how deep (1–60) to search
 * click a move in a line to preview its position on the board (click the board or press Esc to return)
 * hover a move to see its position in a small popup board

The engine is `pygn-mode-engine-executable`.  The panel's settings are saved in
`pygn-mode-board-config-file`.  Analysis needs an Emacs whose xwidgets deliver
page messages to Emacs (zettel-emacs, feature `xwidget-agent-repl-pages`);
elsewhere the panel says so and its controls stay disabled.

## Minor Mode

Enabling `pygn-mode-follow-minor-mode` causes a board rendering to be displayed
and updated after any changes to the cursor position.

## Board Development

The graphical board is a TypeScript page in `board/`, bundled by
[esbuild](https://esbuild.github.io/) into one self-contained file,
`lib/pygn-board.html` (JavaScript, CSS and piece art inlined).  That file is
committed, so package users need no Node.  After changing `board/src`, rebuild
it:

```
make board
```

`make board-test` runs the TypeScript unit tests ([vitest](https://vitest.dev/)).
The piece art is the cburnett set (see `board/pieces/LICENSE.md`).

`make test-server` runs the unit tests of `pygn_server.py`.

## Prior Art

emacs-chess  
<https://github.com/jwiegley/emacs-chess>  
[Comparison to emacs-chess](doc/comparison_to_emacs_chess.md)  

## License

* pygn-mode: [BSD 2-Clause](LICENSE)
* bundled [chess](https://pypi.org/project/chess/) library: [GPL-3+](lib/python/site-packages/chess-1.9.4.dist-info/LICENSE.txt)

## Compatibility and Requirements

GNU Emacs 26.1+, compiled with dynamic module support

[tree-sitter.el](https://github.com/emacs-tree-sitter/elisp-tree-sitter) and [tree-sitter-langs.el](https://github.com/emacs-tree-sitter/tree-sitter-langs)

Python 3.8+

Needed for boards and FENs: [chess](https://pypi.org/project/chess/) (bundled version 1.11.1)

Needed for the interactive board: a graphical Emacs built with xwidgets (`--with-xwidgets`).  Without xwidgets, a graphical Emacs shows the SVG board.

Needed only to rebuild the board page: Node.js and npm (see [Board development](#board-development))

Needed for engine evaluations: [uci-mode](https://github.com/dwcoates/uci-mode)

Needed for jump commands: [ivy-mode.el](https://github.com/abo-abo/swiper)

Uses if present: [nav-flash.el](http://github.com/rolandwalker/nav-flash)

### Requirements Diagnostic

The diagnostic command will check dependencies: Python, `chess` library,
and optional Emacs libraries.

Interactively: <kbd>M-x</kbd> `pygn-mode-run-diagnostic`

Programmatically:

``` elisp
(pygn-mode-run-diagnostic) ; truthy iff diagnostic completed successfully.
```

### Upgrading the [chess](https://pypi.org/project/chess/) library

To use a non-bundled version of the Python [chess](https://pypi.org/project/chess/) library:

```bash
$ pip install chess
```

```elisp
;; can also use customize
;; can also use set a system path
(setq pygn-mode-pythonpath nil)
```
