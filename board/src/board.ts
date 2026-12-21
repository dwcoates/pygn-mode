// DOM rendering of the board.  Everything is positioned in percentages of the
// board's own size, so the browser rescales it with no JS on window resize.

import { BoardState, Piece, displayCell, parseFen, parseSquare, squareKey } from './model';
import { PIECE_URLS } from './pieces';

const SQUARE_PCT = 100 / 8;

function el(cls: string, parent?: HTMLElement): HTMLDivElement {
  const div = document.createElement('div');
  div.className = cls;
  parent?.appendChild(div);
  return div;
}

function place(node: HTMLElement, col: number, row: number): void {
  node.style.left = `${col * SQUARE_PCT}%`;
  node.style.top = `${row * SQUARE_PCT}%`;
}

export class Board {
  private readonly squares: HTMLDivElement;
  private readonly pieces: HTMLDivElement;
  private readonly coords: HTMLDivElement;

  constructor(private readonly root: HTMLElement) {
    const board = el('board', root);
    this.squares = el('layer', board);
    this.coords = el('layer', board);
    this.pieces = el('layer', board);
    this.render({ fen: '8/8/8/8/8/8/8/8', lastMove: null, flipped: false });
  }

  render(state: BoardState): void {
    const placed = parseFen(state.fen);
    const highlighted = new Set(
      (state.lastMove ?? []).map((name) => squareKey(parseSquare(name))),
    );
    this.squares.replaceChildren();
    this.coords.replaceChildren();
    this.pieces.replaceChildren();

    for (let row = 0; row < 8; row++) {
      for (let col = 0; col < 8; col++) {
        const file = state.flipped ? 7 - col : col;
        const rank = state.flipped ? row : 7 - row;
        // a1 is dark, so a square is light when file + rank is odd.
        const light = (file + rank) % 2 === 1;
        const sq = el(`square ${light ? 'light' : 'dark'}`, this.squares);
        place(sq, col, row);
        if (highlighted.has(squareKey({ file, rank }))) {
          sq.classList.add('last-move');
        }
        // Coordinates sit inside the left column and bottom row, in the
        // color of the opposite square, as on chess.com.
        if (col === 0) {
          const label = el(`coord rank ${light ? 'on-light' : 'on-dark'}`, this.coords);
          label.textContent = String(rank + 1);
          place(label, col, row);
        }
        if (row === 7) {
          const label = el(`coord file ${light ? 'on-light' : 'on-dark'}`, this.coords);
          label.textContent = String.fromCharCode(97 + file);
          place(label, col, row);
        }
      }
    }

    for (const [key, piece] of placed) {
      const [file, rank] = key.split(',').map(Number) as [number, number];
      const { col, row } = displayCell({ file, rank }, state.flipped);
      const node = el('piece', this.pieces);
      node.style.backgroundImage = `url("${pieceUrl(piece)}")`;
      place(node, col, row);
    }
  }
}

function pieceUrl(piece: Piece): string {
  const url = PIECE_URLS[`${piece.color}${piece.role.toUpperCase()}`];
  if (url === undefined) {
    throw new Error(`no art for piece ${piece.color}${piece.role}`);
  }
  return url;
}
