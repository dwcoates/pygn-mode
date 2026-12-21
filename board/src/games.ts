// The games list left of the board: the games of the PGN buffer the board
// shows, pushed by pygn-mode (setGames); clicking one asks pygn-mode to go
// to it.

export interface GameSummary {
  index: number;
  white: string;
  black: string;
  result: string;
  event: string;
  date: string;
}

export interface GamesList {
  /** Name of the PGN buffer. */
  source: string;
  /** Index of the game the board shows, or null outside every game. */
  current: number | null;
  games: GameSummary[];
}

function field(v: Record<string, unknown>, key: string): string {
  if (typeof v[key] !== 'string') {
    throw new Error(`game summary needs a string "${key}"`);
  }
  return v[key] as string;
}

export function validateGames(value: unknown): GamesList {
  if (typeof value !== 'object' || value === null || Array.isArray(value)) {
    throw new Error('games list must be an object');
  }
  const v = value as Record<string, unknown>;
  if (typeof v.source !== 'string') {
    throw new Error('games list needs a string "source"');
  }
  if (v.current !== null && !Number.isInteger(v.current)) {
    throw new Error('games list "current" must be an integer or null');
  }
  if (!Array.isArray(v.games)) {
    throw new Error('games list needs a "games" array');
  }
  const games = v.games.map((g: unknown, i: number): GameSummary => {
    if (typeof g !== 'object' || g === null) {
      throw new Error('game summary must be an object');
    }
    const r = g as Record<string, unknown>;
    if (r.index !== i) {
      throw new Error(`game summary ${i} has index ${String(r.index)}`);
    }
    return {
      index: i, white: field(r, 'white'), black: field(r, 'black'),
      result: field(r, 'result'), event: field(r, 'event'), date: field(r, 'date'),
    };
  });
  const current = v.current as number | null;
  if (current !== null && (current < 0 || current >= games.length)) {
    throw new Error(`games list "current" ${current} is out of range`);
  }
  return { source: v.source, current, games };
}

/** "?"-only header values are noise in a list; leave them out. */
export function gameDetail(game: GameSummary): string {
  return [game.result, game.event, game.date]
    .filter((part) => part !== '?' && part !== '' && !/^[?.]+$/.test(part))
    .join(' · ');
}

export class GamesPanel {
  private readonly title: HTMLDivElement;
  private readonly list: HTMLDivElement;

  constructor(root: HTMLElement, private readonly pick: ((index: number) => void) | null) {
    const panel = document.createElement('div');
    panel.className = 'games';
    root.appendChild(panel);
    this.title = document.createElement('div');
    this.title.className = 'games-title';
    panel.appendChild(this.title);
    this.list = document.createElement('div');
    this.list.className = 'games-list';
    panel.appendChild(this.list);
  }

  render(games: GamesList): void {
    this.title.textContent = `${games.games.length} game${games.games.length === 1 ? '' : 's'} · ${games.source}`;
    this.list.replaceChildren();
    for (const game of games.games) {
      const item = document.createElement('div');
      item.className = 'game';
      item.classList.toggle('current', game.index === games.current);
      item.classList.toggle('pickable', this.pick !== null);
      const players = document.createElement('div');
      players.className = 'players';
      players.textContent = `${game.index + 1}. ${game.white} – ${game.black}`;
      const detail = document.createElement('div');
      detail.className = 'detail';
      detail.textContent = gameDetail(game);
      item.append(players, detail);
      const pick = this.pick;
      if (pick) {
        item.addEventListener('click', () => pick(game.index));
      }
      this.list.appendChild(item);
      if (game.index === games.current) {
        // WHY: the list only re-renders when it changed, so keeping the
        // current game visible here does not fight the reader's scrolling.
        requestAnimationFrame(() => item.scrollIntoView({ block: 'nearest' }));
      }
    }
  }
}
