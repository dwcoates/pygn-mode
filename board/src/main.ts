// Entry point.  pygn-mode pushes positions with
//   pygnBoard.setState(<BoardState JSON>)
// via xwidget-webkit-execute-script; the page is loaded once per xwidget.

import { Board } from './board';
import { validateState } from './model';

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

const board = new Board(document.getElementById('app')!);

(window as unknown as { pygnBoard: unknown }).pygnBoard = {
  setState(value: unknown): void {
    try {
      board.render(validateState(value));
      document.getElementById('error')?.remove();
    } catch (e) {
      showError(e instanceof Error ? e.message : String(e));
      throw e;
    }
  },
};
