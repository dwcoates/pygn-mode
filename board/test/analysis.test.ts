import { describe, expect, it } from 'vitest';
import {
  AnalysisController, BoardConfig, PageMessage, validateConfig, validateError, validateUpdate,
} from '../src/analysis';

const START = 'rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1';
const AFTER_E4 = 'rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq - 0 1';
const CONFIG: BoardConfig = { analysis: true, lines: 2, depth: 12, bestMove: true, threats: false };

function update(id: number, kind = 'lines', depth = 1) {
  return {
    id, kind, depth, targetDepth: 12, done: false,
    lines: [{
      multipv: 1, depth, score: { text: '+0.30', cp: 30, mate: null },
      moves: [{ san: 'e4', from: 'e2', to: 'e4', fen: AFTER_E4 }],
    }],
  };
}

function setup() {
  const posted: PageMessage[] = [];
  let changes = 0;
  const c = new AnalysisController((m) => posted.push(m), () => { changes += 1; });
  return { c, posted, changes: () => changes };
}

const position = (fen: string) => ({ fen, lastMove: null, flipped: false });

describe('validateConfig', () => {
  it('accepts a full config', () => {
    expect(validateConfig(CONFIG)).toEqual(CONFIG);
  });
  it.each([
    ['missing key', { analysis: true, lines: 2, depth: 12, bestMove: true }],
    ['extra key', { ...CONFIG, extra: 1 }],
    ['lines out of range', { ...CONFIG, lines: 6 }],
    ['depth out of range', { ...CONFIG, depth: 0 }],
    ['non-integer depth', { ...CONFIG, depth: 1.5 }],
    ['non-boolean', { ...CONFIG, threats: 'yes' }],
    ['array', []],
  ])('rejects %s', (_label, value) => {
    expect(() => validateConfig(value)).toThrow();
  });
});

describe('validateUpdate', () => {
  it('accepts a lines update and keeps a reason', () => {
    expect(validateUpdate(update(3)).lines[0]!.moves[0]!.san).toBe('e4');
    expect(validateUpdate({ ...update(3, 'threat'), lines: [], reason: 'check' }).reason).toBe('check');
  });
  it('accepts mate scores', () => {
    const u = update(1);
    u.lines[0]!.score = { text: '#2', cp: null, mate: 2 } as never;
    expect(validateUpdate(u).lines[0]!.score.mate).toBe(2);
  });
  it.each([
    ['unknown kind', { ...update(1), kind: 'eval' }],
    ['no lines array', { ...update(1), lines: null }],
    ['bad square', { ...update(1), lines: [{ ...update(1).lines[0], moves: [{ san: 'x', from: 'z9', to: 'e4', fen: START }] }] }],
    ['bad fen', { ...update(1), lines: [{ ...update(1).lines[0], moves: [{ san: 'x', from: 'e2', to: 'e4', fen: 'x' }] }] }],
    ['missing id', { ...update(1), id: undefined }],
  ])('rejects %s', (_label, value) => {
    expect(() => validateUpdate(value)).toThrow();
  });
});

describe('validateError', () => {
  it('accepts a null id', () => {
    expect(validateError({ id: null, message: 'm' })).toEqual({ id: null, message: 'm' });
  });
  it('rejects a missing message', () => {
    expect(() => validateError({ id: 1 })).toThrow();
  });
});

describe('AnalysisController', () => {
  it('asks for the saved settings on start', () => {
    const { c, posted } = setup();
    c.start();
    expect(posted).toEqual([{ kind: 'config-get' }]);
  });

  it('starts analysis once both settings and a position are known', () => {
    const { c, posted } = setup();
    c.setPosition(position(START));
    expect(posted).toEqual([]);
    c.setConfig(CONFIG);
    expect(posted).toEqual([{ kind: 'analyze', id: 2, fen: START, lines: 2, depth: 12, threats: false }]);
  });

  it('does not analyze when analysis is off', () => {
    const { c, posted } = setup();
    c.setConfig({ ...CONFIG, analysis: false });
    c.setPosition(position(START));
    expect(posted).toEqual([]);
  });

  it('restarts with a new id on a new position, dropping old results', () => {
    const { c, posted } = setup();
    c.setConfig(CONFIG);
    c.setPosition(position(START));
    const first = posted.at(-1) as { id: number };
    c.onUpdate(update(first.id));
    c.setPosition(position(AFTER_E4));
    const second = posted.at(-1) as { id: number; fen: string };
    expect(second.id).toBeGreaterThan(first.id);
    expect(second.fen).toBe(AFTER_E4);
    expect(c.view().lines).toBeNull();
  });

  it('keeps analysis when the same position is shown again', () => {
    const { c, posted } = setup();
    c.setConfig(CONFIG);
    c.setPosition(position(START));
    const count = posted.length;
    c.setPosition({ ...position(START), flipped: true });
    expect(posted.length).toBe(count);
  });

  it('drops updates and errors of superseded requests', () => {
    const { c, posted } = setup();
    c.setConfig(CONFIG);
    c.setPosition(position(START));
    const id = (posted.at(-1) as { id: number }).id;
    c.onUpdate(update(id - 1));
    c.onError({ id: id - 1, message: 'old' });
    expect(c.view().lines).toBeNull();
    expect(c.view().error).toBeNull();
    c.onUpdate(update(id));
    c.onUpdate(update(id, 'threat'));
    expect(c.view().lines?.id).toBe(id);
    expect(c.view().threat?.kind).toBe('threat');
  });

  it('shows errors of the current request and errors with no id', () => {
    const { c, posted } = setup();
    c.setConfig(CONFIG);
    c.setPosition(position(START));
    const id = (posted.at(-1) as { id: number }).id;
    c.onError({ id, message: 'engine died' });
    expect(c.view().error).toBe('engine died');
    c.onError({ id: null, message: 'server exited' });
    expect(c.view().error).toBe('server exited');
  });

  it('ignores echoed settings after the first copy', () => {
    const { c, posted } = setup();
    c.setConfig(CONFIG);
    c.setPosition(position(START));
    const count = posted.length;
    c.setConfig({ ...CONFIG, lines: 5 });
    expect(c.view().config?.lines).toBe(2);
    expect(posted.length).toBe(count);
  });

  it('saves a setting change and restarts the search when it matters', () => {
    const { c, posted } = setup();
    c.setConfig(CONFIG);
    c.setPosition(position(START));
    c.update({ depth: 30 });
    expect(posted.at(-2)).toEqual({ kind: 'config-set', config: { ...CONFIG, depth: 30 } });
    expect(posted.at(-1)).toMatchObject({ kind: 'analyze', depth: 30 });
  });

  it('saves a best-move toggle without restarting the search', () => {
    const { c, posted } = setup();
    c.setConfig(CONFIG);
    c.setPosition(position(START));
    const count = posted.length;
    c.update({ bestMove: false });
    expect(posted.slice(count)).toEqual([{ kind: 'config-set', config: { ...CONFIG, bestMove: false } }]);
  });

  it('stops the engine when analysis is turned off', () => {
    const { c, posted } = setup();
    c.setConfig(CONFIG);
    c.setPosition(position(START));
    c.update({ analysis: false });
    expect(posted.slice(-2)).toEqual([
      { kind: 'config-set', config: { ...CONFIG, analysis: false } },
      { kind: 'stop' },
    ]);
    expect(c.view().lines).toBeNull();
  });

  it('rejects a change before settings arrive, and an invalid change', () => {
    const { c } = setup();
    expect(() => c.update({ depth: 5 })).toThrow(/not arrived/);
    c.setConfig(CONFIG);
    expect(() => c.update({ lines: 9 })).toThrow();
    expect(c.view().config).toEqual(CONFIG);
  });
});
