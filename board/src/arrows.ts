// Arrow geometry in board units: the board is 8 x 8, square centers sit at
// half units, and the origin is the rendered board's top-left corner.

import { displayCell, parseSquare } from './model';

export interface Arrow {
  from: string;
  to: string;
  kind: 'best' | 'threat';
}

export interface Point {
  x: number;
  y: number;
}

export function squareCenter(name: string, flipped: boolean): Point {
  const { col, row } = displayCell(parseSquare(name), flipped);
  return { x: col + 0.5, y: row + 0.5 };
}

const SHAFT = 0.11; // half-width of the shaft
const HEAD = 0.3;   // half-width of the head
const HEAD_LEN = 0.4;
const START_GAP = 0.25; // the shaft starts this far out of the origin square's center

/**
 * The outline of an arrow from FROM to TO as polygon points, chess.com
 * style: a straight shaft ending in a triangular head that touches the
 * target square's center.
 */
export function arrowPolygon(from: Point, to: Point): Point[] {
  const dx = to.x - from.x;
  const dy = to.y - from.y;
  const len = Math.hypot(dx, dy);
  if (len === 0) {
    throw new Error('an arrow needs two different squares');
  }
  const ux = dx / len;
  const uy = dy / len;
  // Perpendicular unit vector.
  const px = -uy;
  const py = ux;
  const start = { x: from.x + ux * START_GAP, y: from.y + uy * START_GAP };
  const neck = { x: to.x - ux * HEAD_LEN, y: to.y - uy * HEAD_LEN };
  const at = (p: Point, w: number): Point => ({ x: p.x + px * w, y: p.y + py * w });
  return [
    at(start, SHAFT), at(neck, SHAFT), at(neck, HEAD), to,
    at(neck, -HEAD), at(neck, -SHAFT), at(start, -SHAFT),
  ];
}
