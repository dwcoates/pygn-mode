// The analysis panel beside the board: engine controls, engine lines with
// clickable and hoverable moves, and the threat.

import {
  AnalysisController, AnalysisUpdate, AnalysisView, BoardConfig, DEPTH_RANGE, LINES_RANGE, PvMove,
} from './analysis';
import { Board } from './board';
import { labelLine } from './notation';

function make<K extends keyof HTMLElementTagNameMap>(
  tag: K, cls: string, parent?: HTMLElement, text?: string,
): HTMLElementTagNameMap[K] {
  const node = document.createElement(tag);
  node.className = cls;
  if (text !== undefined) {
    node.textContent = text;
  }
  parent?.appendChild(node);
  return node;
}

export interface PanelHooks {
  /** Show the position after MOVE on the main board until dismissed. */
  preview(move: PvMove): void;
}

export class Panel {
  private readonly engineToggle: HTMLButtonElement;
  private readonly bestToggle: HTMLButtonElement;
  private readonly threatToggle: HTMLButtonElement;
  private readonly linesSelect: HTMLSelectElement;
  private readonly depthInput: HTMLInputElement;
  private readonly status: HTMLDivElement;
  private readonly body: HTMLDivElement;
  private readonly popup: HTMLDivElement;
  private readonly popupBoard: Board;
  private baseFen = '';
  private flipped = false;

  constructor(
    root: HTMLElement,
    private readonly controller: AnalysisController,
    private readonly hooks: PanelHooks,
    private readonly channel: boolean,
  ) {
    const panel = make('div', 'panel', root);
    const header = make('div', 'panel-header', panel);
    this.engineToggle = make('button', 'switch', header);
    this.engineToggle.title = 'Engine analysis';
    make('span', 'engine-name', header, 'Engine');
    this.status = make('div', 'status', header);

    const controls = make('div', 'controls', panel);
    this.bestToggle = make('button', 'chip', controls, 'Best move');
    this.threatToggle = make('button', 'chip', controls, 'Threats');
    const linesLabel = make('label', 'field', controls, 'Lines');
    this.linesSelect = make('select', '', linesLabel);
    for (let n = LINES_RANGE[0]; n <= LINES_RANGE[1]; n++) {
      const option = make('option', '', this.linesSelect, String(n));
      option.value = String(n);
    }
    const depthLabel = make('label', 'field', controls, 'Depth');
    this.depthInput = make('input', '', depthLabel);
    this.depthInput.type = 'number';
    this.depthInput.min = String(DEPTH_RANGE[0]);
    this.depthInput.max = String(DEPTH_RANGE[1]);

    this.body = make('div', 'panel-body', panel);
    this.popup = make('div', 'popup', document.body);
    this.popupBoard = new Board(this.popup);

    const toggle = (key: 'analysis' | 'bestMove' | 'threats') => () => {
      const config = this.controller.view().config;
      if (config) {
        this.controller.update({ [key]: !config[key] } as Partial<BoardConfig>);
      }
    };
    this.engineToggle.addEventListener('click', toggle('analysis'));
    this.bestToggle.addEventListener('click', toggle('bestMove'));
    this.threatToggle.addEventListener('click', toggle('threats'));
    // WHY: while a page input holds the focus, Emacs gets no keys, and the
    // move keys would stop working.  Give the keyboard back once it is used.
    for (const input of [this.linesSelect, this.depthInput]) {
      input.addEventListener('change', () => input.blur());
      input.addEventListener('keydown', (e) => {
        if ((e as KeyboardEvent).key === 'Enter' || (e as KeyboardEvent).key === 'Escape') {
          input.blur();
        }
      });
    }
    this.linesSelect.addEventListener('change', () => {
      this.controller.update({ lines: Number(this.linesSelect.value) });
    });
    this.depthInput.addEventListener('change', () => {
      const depth = Number(this.depthInput.value);
      // WHY: an out-of-range entry would be rejected by the config
      // validation; clamp it to what the engine accepts instead of erroring
      // on every keystroke of a half-typed number.
      const clamped = Math.min(DEPTH_RANGE[1], Math.max(DEPTH_RANGE[0], Math.round(depth) || DEPTH_RANGE[0]));
      this.depthInput.value = String(clamped);
      this.controller.update({ depth: clamped });
    });
  }

  render(view: AnalysisView, baseFen: string, flipped: boolean): void {
    this.baseFen = baseFen;
    this.flipped = flipped;
    const config = view.config;
    const ready = this.channel && config !== null;
    for (const control of [this.engineToggle, this.bestToggle, this.threatToggle,
                           this.linesSelect, this.depthInput]) {
      control.disabled = !ready;
    }
    this.engineToggle.classList.toggle('on', !!config?.analysis);
    this.bestToggle.classList.toggle('on', !!config?.bestMove);
    this.threatToggle.classList.toggle('on', !!config?.threats);
    if (config) {
      this.linesSelect.value = String(config.lines);
      if (document.activeElement !== this.depthInput) {
        this.depthInput.value = String(config.depth);
      }
    }

    this.body.replaceChildren();
    this.status.textContent = '';
    if (!this.channel) {
      make('div', 'notice', this.body,
           'Engine analysis needs an Emacs whose xwidgets deliver page messages ' +
           '(zettel-emacs, feature xwidget-agent-repl-pages).');
      return;
    }
    if (view.error) {
      make('div', 'notice error', this.body, view.error);
    }
    if (!config?.analysis) {
      return;
    }
    const lines = view.lines;
    this.status.textContent = lines
      ? `depth ${lines.depth}/${lines.targetDepth}${lines.done ? '' : ' …'}`
      : 'starting …';
    if (lines) {
      for (const line of lines.lines) {
        this.renderLine(line.score.text, line.score.cp, line.score.mate, line.moves, 'line');
      }
      if (lines.done && lines.lines.length === 0) {
        make('div', 'notice', this.body, 'No legal moves.');
      }
    }
    if (config.threats) {
      this.renderThreat(view.threat);
    }
  }

  private renderThreat(threat: AnalysisUpdate | null): void {
    const row = make('div', 'threat-title', this.body, 'Threat');
    if (!threat) {
      row.textContent = 'Threat …';
      return;
    }
    if (threat.reason === 'check') {
      make('div', 'notice', this.body, 'In check: no threat search.');
      return;
    }
    const line = threat.lines[0];
    if (line) {
      // The threat is the opponent's move from the same position, so its
      // moves are numbered as if the opponent were to move.
      const fields = this.baseFen.split(/\s+/);
      fields[1] = fields[1] === 'w' ? 'b' : 'w';
      this.renderLine(line.score.text, line.score.cp, line.score.mate, line.moves, 'line threat',
                      fields.join(' '));
    }
  }

  private renderLine(text: string, cp: number | null, mate: number | null, moves: PvMove[],
                     cls: string, fen = this.baseFen): void {
    const row = make('div', cls, this.body);
    const whiteAhead = mate !== null ? mate > 0 : (cp ?? 0) >= 0;
    make('span', `score ${whiteAhead ? 'white' : 'black'}`, row, text);
    const list = make('span', 'moves', row);
    for (const { number, move } of labelLine(fen, moves)) {
      const item = make('span', 'move', list);
      if (number) {
        make('span', 'number', item, number);
      }
      const san = make('span', 'san', item, move.san);
      san.addEventListener('click', () => this.hooks.preview(move));
      san.addEventListener('mouseenter', (e) => this.showPopup(move, e));
      san.addEventListener('mousemove', (e) => this.placePopup(e));
      san.addEventListener('mouseleave', () => this.popup.classList.remove('shown'));
    }
  }

  private showPopup(move: PvMove, e: MouseEvent): void {
    this.popupBoard.render({ fen: move.fen, lastMove: [move.from, move.to], flipped: this.flipped });
    this.popup.classList.add('shown');
    this.placePopup(e);
  }

  private placePopup(e: MouseEvent): void {
    const size = this.popup.offsetWidth;
    const margin = 12;
    // Keep the popup inside the viewport, preferring below-right of the cursor.
    const x = Math.min(e.clientX + margin, window.innerWidth - size - 4);
    const y = e.clientY + margin + size > window.innerHeight
      ? e.clientY - margin - size
      : e.clientY + margin;
    this.popup.style.left = `${Math.max(4, x)}px`;
    this.popup.style.top = `${Math.max(4, y)}px`;
  }
}
