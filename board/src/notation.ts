// Move-number labels for engine lines.

import { PvMove } from './analysis';

export interface LabelledMove {
  /** "18.", "18..." or "" when the number is implied by the previous move. */
  number: string;
  move: PvMove;
}

/** Number each move of a line that starts from the position FEN. */
export function labelLine(fen: string, moves: PvMove[]): LabelledMove[] {
  const fields = fen.trim().split(/\s+/);
  let white = fields[1] !== 'b';
  let fullmove = Number(fields[5] ?? '1');
  if (!Number.isInteger(fullmove) || fullmove < 1) {
    throw new Error(`bad FEN fullmove number: ${JSON.stringify(fen)}`);
  }
  return moves.map((move, i) => {
    let number = '';
    if (white) {
      number = `${fullmove}.`;
    } else if (i === 0) {
      number = `${fullmove}...`;
    }
    if (!white) {
      fullmove += 1;
    }
    white = !white;
    return { number, move };
  });
}
