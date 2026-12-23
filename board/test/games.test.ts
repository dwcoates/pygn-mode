import { describe, expect, it } from 'vitest';
import { gameDetail, validateGames } from '../src/games';

const game = (index: number, extra = {}) => ({
  index, white: 'Ann', black: 'Bob', result: '1-0', event: 'Open', date: '2020.01.01', ...extra,
});

describe('validateGames', () => {
  it('accepts a list with a current game', () => {
    const g = validateGames({ source: 'a.pgn', current: 1, games: [game(0), game(1)] });
    expect(g.current).toBe(1);
    expect(g.games[1]!.white).toBe('Ann');
  });
  it('accepts a null current game and an empty list', () => {
    expect(validateGames({ source: 'a.pgn', current: null, games: [] }).games).toEqual([]);
  });
  it.each([
    ['not an object', []],
    ['no source', { current: null, games: [] }],
    ['current out of range', { source: 's', current: 2, games: [game(0)] }],
    ['current not integer', { source: 's', current: 'x', games: [] }],
    ['index out of order', { source: 's', current: null, games: [game(1)] }],
    ['missing tag', { source: 's', current: null, games: [{ index: 0, white: 'a' }] }],
  ])('rejects %s', (_label, value) => {
    expect(() => validateGames(value)).toThrow();
  });
});

describe('gameDetail', () => {
  it('joins the known details', () => {
    expect(gameDetail(game(0))).toBe('1-0 · Open · 2020.01.01');
  });
  it('drops unknown "?" values and "????.??.??" dates', () => {
    expect(gameDetail(game(0, { result: '*', event: '?', date: '????.??.??' }))).toBe('*');
  });
});
