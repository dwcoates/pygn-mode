// Entry point.  pygn-mode calls, via xwidget-webkit-execute-script:
//   pygnBoard.setState(<BoardState>)       a new position to show
//   pygnBoard.setGames(<GamesList>)        the PGN buffer's games
//   pygnBoard.endPreview()                 leave an engine line's preview
//   pygnBoard.setConfig(<BoardConfig>)     the saved settings (and echoes)
//   pygnBoard.onAnalysis(<AnalysisUpdate>) streamed engine output
//   pygnBoard.onAnalysisError(<error>)
// The page asks for analysis by posting JSON to
// window.webkit.messageHandlers.agentRepl, which pygn-mode receives as an
// xwidget script-message event.  The page is loaded once per xwidget.

import { AnalysisController, PageMessage, PvMove } from './analysis';
import { Arrow } from './arrows';
import { Board } from './board';
import { GamesPanel, validateGames } from './games';
import { BoardState, validateState } from './model';
import { Panel } from './panel';

interface MessageHandler {
  postMessage(body: string): void;
}

function emacsHandler(): MessageHandler | undefined {
  return (window as unknown as {
    webkit?: { messageHandlers?: { agentRepl?: MessageHandler } };
  }).webkit?.messageHandlers?.agentRepl;
}

function showError(message: string): void {
  console.error(`[pygn-board] ${message}`);
  let banner = document.getElementById('error');
  if (!banner) {
    banner = document.createElement('div');
    banner.id = 'error';
    document.body.appendChild(banner);
  }
  banner.textContent = message;
}

/** Run F; show and rethrow any error so a bad message is never silent. */
function loudly(f: () => void): void {
  try {
    f();
  } catch (e) {
    showError(e instanceof Error ? e.message : String(e));
    throw e;
  }
}

const app = document.getElementById('app')!;
const handler = emacsHandler();
const gamesPanel = new GamesPanel(app, handler ? (index) => post({ kind: 'goto-game', index }) : null);
const boardWrap = document.createElement('div');
boardWrap.className = 'board-wrap';
app.appendChild(boardWrap);
const board = new Board(boardWrap);
const banner = document.createElement('div');
banner.className = 'preview-banner';
banner.textContent = 'Previewing engine line · click or Esc to return';
board.element.appendChild(banner);

let position: BoardState | null = null;
let preview: PvMove | null = null;

function post(message: PageMessage): void {
  if (!handler) {
    throw new Error('this Emacs delivers no page messages');
  }
  handler.postMessage(JSON.stringify(message));
}

const controller = new AnalysisController(post, () => render());
const panel = new Panel(app, controller, {
  preview(move) {
    preview = move;
    render();
  },
}, handler !== undefined);

function arrows(): Arrow[] {
  const view = controller.view();
  const config = view.config;
  const out: Arrow[] = [];
  if (!config?.analysis) {
    return out;
  }
  const best = view.lines?.lines[0]?.moves[0];
  if (config.bestMove && best) {
    out.push({ from: best.from, to: best.to, kind: 'best' });
  }
  const threat = view.threat?.lines[0]?.moves[0];
  if (config.threats && threat) {
    out.push({ from: threat.from, to: threat.to, kind: 'threat' });
  }
  return out;
}

function render(): void {
  if (!position) {
    return;
  }
  if (preview) {
    board.render({ fen: preview.fen, lastMove: [preview.from, preview.to], flipped: position.flipped });
  } else {
    board.render(position, arrows());
  }
  board.element.classList.toggle('previewing', preview !== null);
  panel.render(controller.view(), position.fen, position.flipped);
}

function endPreview(): void {
  if (preview) {
    preview = null;
    render();
  }
}

board.element.addEventListener('click', endPreview);
document.addEventListener('keydown', (e) => {
  if (e.key === 'Escape') {
    endPreview();
  }
});

(window as unknown as { pygnBoard: unknown }).pygnBoard = {
  setState(value: unknown): void {
    loudly(() => {
      position = validateState(value);
      preview = null;
      document.getElementById('error')?.remove();
      controller.setPosition(position);
      render();
    });
  },
  setGames(value: unknown): void {
    loudly(() => gamesPanel.render(validateGames(value)));
  },
  // pygn-mode calls this for Escape: Emacs, not the page, receives keys.
  endPreview,
  setConfig(value: unknown): void {
    loudly(() => controller.setConfig(value));
  },
  onAnalysis(value: unknown): void {
    loudly(() => controller.onUpdate(value));
  },
  onAnalysisError(value: unknown): void {
    loudly(() => controller.onError(value));
  },
};

if (handler) {
  controller.start();
}
