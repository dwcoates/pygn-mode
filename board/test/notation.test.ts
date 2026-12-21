import { describe, expect, it } from 'vitest';
import { labelLine } from '../src/notation';
import { arrowPolygon, squareCenter } from '../src/arrows';

const mv = (san: string) => ({ san, from: 'e2', to: 'e4', fen: '8/8/8/8/8/8/8/8 w - - 0 1' });

describe('labelLine', () => {
  it('numbers a line starting with White', () => {
    const out = labelLine('x w - - 0 7', [mv('e4'), mv('e5'), mv('Nf3')]);
    expect(out.map((l) => l.number)).toEqual(['7.', '', '8.']);
  });
  it('numbers a line starting with Black', () => {
    const out = labelLine('x b - - 0 18', [mv('Kh6'), mv('Nf7+'), mv('Kg6')]);
    expect(out.map((l) => l.number)).toEqual(['18...', '19.', '']);
  });
  it('rejects a bad fullmove number', () => {
    expect(() => labelLine('x w - - 0 0', [mv('e4')])).toThrow(/fullmove/);
  });
});

describe('arrows', () => {
  it('puts square centers at half units, honoring orientation', () => {
    expect(squareCenter('a1', false)).toEqual({ x: 0.5, y: 7.5 });
    expect(squareCenter('a1', true)).toEqual({ x: 7.5, y: 0.5 });
  });
  it('ends the arrow tip on the target center and stays symmetric', () => {
    const points = arrowPolygon({ x: 4.5, y: 6.5 }, { x: 4.5, y: 4.5 });
    expect(points).toHaveLength(7);
    expect(points[3]).toEqual({ x: 4.5, y: 4.5 });
    expect(points[0]!.x + points[6]!.x).toBeCloseTo(9);
  });
  it('rejects a zero-length arrow', () => {
    expect(() => arrowPolygon({ x: 1, y: 1 }, { x: 1, y: 1 })).toThrow();
  });
});
