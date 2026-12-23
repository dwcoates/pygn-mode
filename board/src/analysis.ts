// Engine analysis: the messages exchanged with pygn-mode, and the controller
// that owns the analysis state.  The controller is DOM-free; the panel
// renders whatever it holds.

import { BoardState, parseFen, parseSquare } from './model';

export interface Score {
  text: string;
  cp: number | null;
  mate: number | null;
}

export interface PvMove {
  san: string;
  from: string;
  to: string;
  /** Position after this move. */
  fen: string;
}

export interface EngineLine {
  multipv: number;
  depth: number;
  score: Score;
  moves: PvMove[];
}

/** One :analysis response of pygn_server.py's analysis mode. */
export interface AnalysisUpdate {
  id: number;
  kind: 'lines' | 'threat';
  depth: number;
  targetDepth: number;
  done: boolean;
  lines: EngineLine[];
  /** Set when a threat search was impossible ("check"). */
  reason?: string;
}

export interface AnalysisError {
  id: number | null;
  message: string;
}

/** The board's saved settings, owned by the analysis server's config file. */
export interface BoardConfig {
  analysis: boolean;
  lines: number;
  depth: number;
  bestMove: boolean;
  threats: boolean;
}

export const LINES_RANGE: [number, number] = [1, 5];
export const DEPTH_RANGE: [number, number] = [1, 60];

/** What the page posts to Emacs. */
export type PageMessage =
  | { kind: 'analyze'; id: number; fen: string; lines: number; depth: number; threats: boolean }
  | { kind: 'stop' }
  | { kind: 'goto-game'; index: number }
  | { kind: 'config-get' }
  | { kind: 'config-set'; config: BoardConfig };

function obj(value: unknown, what: string): Record<string, unknown> {
  if (typeof value !== 'object' || value === null || Array.isArray(value)) {
    throw new Error(`${what} must be an object`);
  }
  return value as Record<string, unknown>;
}

function num(v: Record<string, unknown>, key: string, what: string): number {
  if (typeof v[key] !== 'number' || !Number.isInteger(v[key])) {
    throw new Error(`${what} needs an integer "${key}"`);
  }
  return v[key] as number;
}

function bool(v: Record<string, unknown>, key: string, what: string): boolean {
  if (typeof v[key] !== 'boolean') {
    throw new Error(`${what} needs a boolean "${key}"`);
  }
  return v[key] as boolean;
}

function str(v: Record<string, unknown>, key: string, what: string): string {
  if (typeof v[key] !== 'string') {
    throw new Error(`${what} needs a string "${key}"`);
  }
  return v[key] as string;
}

function inRange(value: number, [low, high]: [number, number], what: string): number {
  if (value < low || value > high) {
    throw new Error(`${what} must be within ${low}..${high}, got ${value}`);
  }
  return value;
}

export function validateConfig(value: unknown): BoardConfig {
  const v = obj(value, 'board config');
  const keys = Object.keys(v).sort().join(',');
  if (keys !== 'analysis,bestMove,depth,lines,threats') {
    throw new Error(`board config has keys ${keys}`);
  }
  return {
    analysis: bool(v, 'analysis', 'board config'),
    lines: inRange(num(v, 'lines', 'board config'), LINES_RANGE, 'board config "lines"'),
    depth: inRange(num(v, 'depth', 'board config'), DEPTH_RANGE, 'board config "depth"'),
    bestMove: bool(v, 'bestMove', 'board config'),
    threats: bool(v, 'threats', 'board config'),
  };
}

function validateMove(value: unknown): PvMove {
  const v = obj(value, 'engine move');
  const move = {
    san: str(v, 'san', 'engine move'),
    from: str(v, 'from', 'engine move'),
    to: str(v, 'to', 'engine move'),
    fen: str(v, 'fen', 'engine move'),
  };
  parseSquare(move.from);
  parseSquare(move.to);
  parseFen(move.fen);
  return move;
}

function validateLine(value: unknown): EngineLine {
  const v = obj(value, 'engine line');
  const s = obj(v.score, 'engine score');
  if (!Array.isArray(v.moves)) {
    throw new Error('engine line needs a "moves" array');
  }
  return {
    multipv: num(v, 'multipv', 'engine line'),
    depth: num(v, 'depth', 'engine line'),
    score: {
      text: str(s, 'text', 'engine score'),
      cp: s.cp === null ? null : num(s, 'cp', 'engine score'),
      mate: s.mate === null ? null : num(s, 'mate', 'engine score'),
    },
    moves: v.moves.map(validateMove),
  };
}

export function validateUpdate(value: unknown): AnalysisUpdate {
  const v = obj(value, 'analysis update');
  const kind = str(v, 'kind', 'analysis update');
  if (kind !== 'lines' && kind !== 'threat') {
    throw new Error(`analysis update has unknown kind ${JSON.stringify(kind)}`);
  }
  if (!Array.isArray(v.lines)) {
    throw new Error('analysis update needs a "lines" array');
  }
  const update: AnalysisUpdate = {
    id: num(v, 'id', 'analysis update'),
    kind,
    depth: num(v, 'depth', 'analysis update'),
    targetDepth: num(v, 'targetDepth', 'analysis update'),
    done: bool(v, 'done', 'analysis update'),
    lines: v.lines.map(validateLine),
  };
  if (v.reason !== undefined) {
    update.reason = str(v, 'reason', 'analysis update');
  }
  return update;
}

export function validateError(value: unknown): AnalysisError {
  const v = obj(value, 'analysis error');
  return {
    id: v.id === null ? null : num(v, 'id', 'analysis error'),
    message: str(v, 'message', 'analysis error'),
  };
}

/** What the panel shows: a snapshot of the controller. */
export interface AnalysisView {
  /** null until pygn-mode has sent the saved settings. */
  config: BoardConfig | null;
  lines: AnalysisUpdate | null;
  threat: AnalysisUpdate | null;
  error: string | null;
}

/**
 * Owns analysis requests.  Every request gets a fresh id, and updates
 * carrying any other id are dropped, so a superseded search can never
 * overwrite the current one however late its updates arrive.
 */
export class AnalysisController {
  private config: BoardConfig | null = null;
  private position: BoardState | null = null;
  private requestId = 0;
  private lines: AnalysisUpdate | null = null;
  private threat: AnalysisUpdate | null = null;
  private error: string | null = null;

  constructor(
    private readonly post: (message: PageMessage) => void,
    private readonly changed: () => void,
  ) {}

  view(): AnalysisView {
    return { config: this.config, lines: this.lines, threat: this.threat, error: this.error };
  }

  /** Ask pygn-mode for the saved settings. */
  start(): void {
    this.post({ kind: 'config-get' });
  }

  /** pygn-mode showed a new position. */
  setPosition(position: BoardState): void {
    const moved = this.position?.fen !== position.fen;
    this.position = position;
    if (moved) {
      this.restart();
    }
  }

  /**
   * pygn-mode sent the settings.  The first copy is the saved settings; every
   * later one only echoes a config-set this page sent, so it changes nothing.
   */
  setConfig(value: unknown): void {
    const config = validateConfig(value);
    if (this.config !== null) {
      return;
    }
    this.config = config;
    this.restart();
  }

  /** Change settings, save them, and restart the search when it depends on them. */
  update(patch: Partial<BoardConfig>): void {
    if (this.config === null) {
      throw new Error('board settings have not arrived from pygn-mode yet');
    }
    const before = this.config;
    const config = validateConfig({ ...before, ...patch });
    this.config = config;
    this.post({ kind: 'config-set', config });
    const searchChanged =
      config.analysis !== before.analysis || config.lines !== before.lines ||
      config.depth !== before.depth || config.threats !== before.threats;
    if (searchChanged) {
      if (!config.analysis) {
        this.post({ kind: 'stop' });
      }
      this.restart();
    } else {
      this.changed();
    }
  }

  onUpdate(value: unknown): void {
    const update = validateUpdate(value);
    if (update.id !== this.requestId) {
      return;
    }
    if (update.kind === 'lines') {
      this.lines = update;
    } else {
      this.threat = update;
    }
    this.changed();
  }

  onError(value: unknown): void {
    const error = validateError(value);
    if (error.id !== null && error.id !== this.requestId) {
      return;
    }
    this.error = error.message;
    this.changed();
  }

  private restart(): void {
    this.requestId += 1;
    this.lines = null;
    this.threat = null;
    this.error = null;
    if (this.config?.analysis && this.position) {
      this.post({
        kind: 'analyze',
        id: this.requestId,
        fen: this.position.fen,
        lines: this.config.lines,
        depth: this.config.depth,
        threats: this.config.threats,
      });
    }
    this.changed();
  }
}
