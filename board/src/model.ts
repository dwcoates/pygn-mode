// Board model: FEN parsing and the state pushed in by pygn-mode.

export type Color = 'w' | 'b';
export type Role = 'k' | 'q' | 'r' | 'b' | 'n' | 'p';

export interface Piece {
  color: Color;
  role: Role;
}

/** A square as zero-based file (a=0) and rank (1=0). */
export interface Square {
  file: number;
  rank: number;
}

/** The state pygn_server.py's :pgn-to-board-state command returns, as JSON. */
export interface BoardState {
  fen: string;
  /** [from, to] in algebraic notation, or null when no move has been played. */
  lastMove: [string, string] | null;
  flipped: boolean;
}

const ROLES = 'kqrbnp';

export function squareKey(sq: Square): string {
  return `${sq.file},${sq.rank}`;
}

export function parseSquare(name: string): Square {
  const m = /^([a-h])([1-8])$/.exec(name);
  if (!m) {
    throw new Error(`bad square name: ${JSON.stringify(name)}`);
  }
  return { file: m[1]!.charCodeAt(0) - 97, rank: Number(m[2]) - 1 };
}

export function squareName(sq: Square): string {
  return String.fromCharCode(97 + sq.file) + String(sq.rank + 1);
}

/**
 * Parse the piece-placement field of a FEN into a map keyed by squareKey().
 * Only the first FEN field matters for display; it is validated strictly.
 */
export function parseFen(fen: string): Map<string, Piece> {
  const placement = fen.trim().split(/\s+/)[0] ?? '';
  const rows = placement.split('/');
  if (rows.length !== 8) {
    throw new Error(`bad FEN, expected 8 ranks: ${JSON.stringify(fen)}`);
  }
  const pieces = new Map<string, Piece>();
  rows.forEach((row, i) => {
    const rank = 7 - i;
    let file = 0;
    for (const ch of row) {
      if (/[1-8]/.test(ch)) {
        file += Number(ch);
        continue;
      }
      const lower = ch.toLowerCase();
      if (!ROLES.includes(lower) || ch.length !== 1) {
        throw new Error(`bad FEN piece ${JSON.stringify(ch)}: ${JSON.stringify(fen)}`);
      }
      if (file > 7) {
        throw new Error(`bad FEN, rank overflows: ${JSON.stringify(fen)}`);
      }
      pieces.set(squareKey({ file, rank }), {
        color: ch === lower ? 'b' : 'w',
        role: lower as Role,
      });
      file += 1;
    }
    if (file !== 8) {
      throw new Error(`bad FEN, rank ${rank + 1} has ${file} files: ${JSON.stringify(fen)}`);
    }
  });
  return pieces;
}

/** Validate an untyped value (decoded JSON) as a BoardState; throws on any mismatch. */
export function validateState(value: unknown): BoardState {
  if (typeof value !== 'object' || value === null) {
    throw new Error('board state must be an object');
  }
  const v = value as Record<string, unknown>;
  if (typeof v.fen !== 'string') {
    throw new Error('board state needs a string "fen"');
  }
  if (typeof v.flipped !== 'boolean') {
    throw new Error('board state needs a boolean "flipped"');
  }
  let lastMove: [string, string] | null = null;
  if (v.lastMove !== null) {
    if (!Array.isArray(v.lastMove) || v.lastMove.length !== 2 ||
        typeof v.lastMove[0] !== 'string' || typeof v.lastMove[1] !== 'string') {
      throw new Error('board state "lastMove" must be null or [from, to]');
    }
    parseSquare(v.lastMove[0]);
    parseSquare(v.lastMove[1]);
    lastMove = [v.lastMove[0], v.lastMove[1]];
  }
  parseFen(v.fen);
  return { fen: v.fen, lastMove, flipped: v.flipped };
}

/**
 * Display position of a square as column/row (0..7, from the top-left of the
 * rendered board), given the board orientation.
 */
export function displayCell(sq: Square, flipped: boolean): { col: number; row: number } {
  return flipped
    ? { col: 7 - sq.file, row: sq.rank }
    : { col: sq.file, row: 7 - sq.rank };
}
