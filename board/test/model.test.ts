import { describe, expect, it } from 'vitest';
import {
  displayCell, parseFen, parseSquare, squareKey, squareName, validateState,
} from '../src/model';

const START = 'rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1';

describe('parseSquare / squareName', () => {
  it.each([['a1', 0, 0], ['h8', 7, 7], ['e4', 4, 3]])('%s', (name, file, rank) => {
    expect(parseSquare(name)).toEqual({ file, rank });
    expect(squareName({ file, rank })).toBe(name);
  });
  it.each(['i1', 'a9', 'e', '', 'E4'])('rejects %j', (name) => {
    expect(() => parseSquare(name)).toThrow(/bad square/);
  });
});

describe('parseFen', () => {
  it('parses the starting position', () => {
    const pieces = parseFen(START);
    expect(pieces.size).toBe(32);
    expect(pieces.get(squareKey(parseSquare('e1')))).toEqual({ color: 'w', role: 'k' });
    expect(pieces.get(squareKey(parseSquare('d8')))).toEqual({ color: 'b', role: 'q' });
    expect(pieces.get(squareKey(parseSquare('e4')))).toBeUndefined();
  });
  it('parses an empty board', () => {
    expect(parseFen('8/8/8/8/8/8/8/8').size).toBe(0);
  });
  it.each([
    ['too few ranks', '8/8/8/8/8/8/8'],
    ['short rank', '7/8/8/8/8/8/8/8'],
    ['long rank', '9/8/8/8/8/8/8/8'],
    ['overflow', 'rnbqkbnrr/8/8/8/8/8/8/8'],
    ['bad piece', 'x7/8/8/8/8/8/8/8'],
    ['empty', ''],
  ])('rejects %s', (_label, fen) => {
    expect(() => parseFen(fen)).toThrow(/bad FEN/);
  });
});

describe('validateState', () => {
  it('accepts a state with a last move', () => {
    const s = validateState({ fen: START, lastMove: ['e2', 'e4'], flipped: false });
    expect(s.lastMove).toEqual(['e2', 'e4']);
  });
  it('accepts a null last move', () => {
    expect(validateState({ fen: START, lastMove: null, flipped: true }).flipped).toBe(true);
  });
  it.each([
    ['non-object', 3],
    ['null', null],
    ['missing fen', { lastMove: null, flipped: false }],
    ['non-boolean flipped', { fen: START, lastMove: null, flipped: 'no' }],
    ['undefined lastMove', { fen: START, flipped: false }],
    ['short lastMove', { fen: START, lastMove: ['e2'], flipped: false }],
    ['bad lastMove square', { fen: START, lastMove: ['e2', 'z9'], flipped: false }],
    ['bad fen', { fen: 'nope', lastMove: null, flipped: false }],
  ])('rejects %s', (_label, value) => {
    expect(() => validateState(value)).toThrow();
  });
});

describe('displayCell', () => {
  it('puts a1 bottom-left and h8 top-right when not flipped', () => {
    expect(displayCell(parseSquare('a1'), false)).toEqual({ col: 0, row: 7 });
    expect(displayCell(parseSquare('h8'), false)).toEqual({ col: 7, row: 0 });
  });
  it('rotates the board when flipped', () => {
    expect(displayCell(parseSquare('a1'), true)).toEqual({ col: 7, row: 0 });
    expect(displayCell(parseSquare('h8'), true)).toEqual({ col: 0, row: 7 });
  });
});
