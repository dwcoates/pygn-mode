#!/usr/bin/env python
#
# pygn_server
#
# driver for Emacs mode pygn-mode.el
#
# notes
#
#     requires chess library
#
#     documentation of the server protocol is at doc/server.md
#
# bugs
#
# todo
#

###
### version
###

__version__ = '0.7.0'

###
### imports
###

import sys
import argparse
import signal
import io
import re
import atexit
import shlex
import logging
import traceback
import collections
import os
import tempfile
import threading
import json

import chess.pgn
import chess.svg
import chess.engine

###
### logging
###

def setup_logging(log_file=None, debug=False):
    """Configure the [pygn-mode] logger.

    Format matches the Elisp side: HH:MM:SS.mmm [pygn-mode] <message>.
    No severity level in the output — matches claude-repl convention.

    File sink (when log_file is given):
      debug=False  captures INFO+  (pgn_log lines, not pgn_log_verbose)
      debug=True   captures DEBUG+ (both pgn_log and pgn_log_verbose)

    Stderr sink:
      debug=False  captures WARNING+ only (errors surfaced to Emacs)
      debug=True   captures DEBUG+ (all lines visible during debugging)
    """
    fmt = logging.Formatter('%(asctime)s.%(msecs)03d [pygn-mode] %(message)s',
                            datefmt='%H:%M:%S')
    root = logging.getLogger('pygn-mode')
    root.setLevel(logging.DEBUG)

    stderr_handler = logging.StreamHandler(sys.stderr)
    stderr_handler.setLevel(logging.DEBUG if debug else logging.WARNING)
    stderr_handler.setFormatter(fmt)
    root.addHandler(stderr_handler)

    if log_file:
        try:
            file_handler = logging.FileHandler(log_file, encoding='utf-8')
            file_handler.setLevel(logging.DEBUG if debug else logging.INFO)
            file_handler.setFormatter(fmt)
            root.addHandler(file_handler)
        except OSError as e:
            root.warning("Could not open log file %s: %s", log_file, e)

    return root

_logger = logging.getLogger('pygn-mode')

def pgn_log(msg, *args):
    """Standard log: always to file (when configured), to stderr when --debug.
    Mirrors Elisp pygn-mode--log: file-always, echo-when-debug."""
    _logger.info(msg, *args)

def pgn_log_verbose(msg, *args):
    """Verbose log: file and stderr only when --debug is active.
    Mirrors Elisp pygn-mode--log-verbose: only in verbose/debug mode."""
    _logger.debug(msg, *args)

###
### file-scoped variables
###

ENGINES = {}

###
### subroutines
###

def instantiate_engine(engine_path, role='default'):
    """Return a live engine for ENGINE_PATH, one process per ROLE.

    Concurrent searches (analysis lines and threats) each need their own
    engine process, so they ask for different roles.
    """
    key = (engine_path, role)
    if not key in ENGINES:
        ENGINES[key] = chess.engine.SimpleEngine.popen_uci(engine_path, timeout=None)
    try:
        ENGINES[key].ping()
    except Exception:
        ENGINES[key] = chess.engine.SimpleEngine.popen_uci(engine_path, timeout=None)
    return ENGINES[key]

def cleanup():
    for e in ENGINES.values():
        try:
            e.quit()
        except:
            pass

def pgn_to_board_callback(_game,board,last_move,_last_fen,args):
    if args.board_format[0] == 'svg':
        svg = chess.svg.board(board=board,
                              lastmove=last_move,
                              size=args.pixels[0],
                              flipped=args.flipped)
        svg = re.sub(r'\r?\n', r' ', svg)
        return f':board-svg {svg}'
    elif args.board_format[0] == 'text':
        text = board.unicode(borders=True)
        text = re.sub(r'·', ' ', text)
        text = re.sub(r'-----------------', '├───┼───┼───┼───┼───┼───┼───┼───┤', text)
        text = re.sub(r'\A  ├───┼───┼───┼───┼───┼───┼───┼───┤', '  ┌───┬───┬───┬───┬───┬───┬───┬───┐', text)
        text = re.sub(r'├───┼───┼───┼───┼───┼───┼───┼───┤\n   a', '└───┴───┴───┴───┴───┴───┴───┴───┘\n   a', text)
        text = re.sub( r'a b c d e f g h',   ' a   b   c   d   e   f   g   h',   text)
        text = re.sub(r'\|', ' │ ', text)
        text = re.sub(r'^(\d) ', '\\1', text, flags=re.MULTILINE)
        text = text.translate(str.maketrans('♖♘♗♕♔♙♜♞♝♛♚♟⭘','RNBQKPrnbqkp '))
        text = re.sub(r'\n', '\\\\n', text)
        return f':board-text {text}'
    else:
        pgn_log("pgn-to-board-callback: bad board_format value=%s", args.board_format[0])
        return None

def pgn_to_board_state_callback(_game,board,last_move,_last_fen,args):
    """Return what the xwidget board page needs, as one-line JSON.

    last_move is False when no move has been played yet.
    """
    state = {'fen': board.fen(),
             'lastMove': ([chess.square_name(last_move.from_square),
                           chess.square_name(last_move.to_square)]
                          if last_move else None),
             'flipped': args.flipped}
    return f':board-state {json.dumps(state)}'

def pgn_to_fen_callback(_game,board,_last_move,_last_fen,_args):
    return f':fen {board.fen()}'

def pgn_to_score_callback(_game,board,_last_move,_last_fen,args):
    engine = instantiate_engine(args.engine[0])
    uci_info = engine.analyse(board, chess.engine.Limit(depth=args.depth))
    return f':score {uci_info["score"]}'

def pgn_to_mainline_callback(game,_board,_last_move,_last_fen,_args):
    clean_exporter = chess.pgn.StringExporter(columns=None,
                                              headers=False,
                                              variations=False,
                                              comments=False)
    mainline = game.accept(clean_exporter)
    mainline = re.sub(r'\s+\S+\Z', '', mainline)
    return f':san {mainline}'

# todo should all responses be in sexp form?
def pgn_to_last_move_info_callback(_game,_board,last_move,last_fen,_args):
    return f':last-move-info (:fen "{shlex.quote(last_fen)}" :move-uci "{shlex.quote(last_move.uci())}")'

CALLBACKS = {
    ':pgn-to-fen': pgn_to_fen_callback,
    ':pgn-to-board': pgn_to_board_callback,
    ':pgn-to-board-state': pgn_to_board_state_callback,
    ':pgn-to-score': pgn_to_score_callback,
    ':pgn-to-mainline': pgn_to_mainline_callback,
    ':pgn-to-last-move-info': pgn_to_last_move_info_callback,
}

REQUEST_RE = re.compile(r'\A:version\s+(\S+)\s+(:\S+)(.*?)\s+--\s+(:\S+)\s+(\S.*)\n')

Request = collections.namedtuple('Request', ['command', 'args', 'payload_type', 'payload'])

def parse_request(input_str, argparser, commands, where):
    """Parse one request line into a Request, or log why not and return None.

    COMMANDS is the collection of commands this loop accepts; WHERE names
    the loop in log lines.
    """
    match = REQUEST_RE.search(input_str)
    if not match:
        pgn_log("%s: could not parse request: %r", where, input_str[:200])
        return None
    [req_version,
     req_command,
     req_options,
     req_payload_type,
     req_payload] = match.groups()

    pgn_log_verbose("%s: cmd=%s payload-type=%s payload-len=%d",
                    where, req_command, req_payload_type, len(req_payload))

    if not req_version == __version__:
        pgn_log("%s: version mismatch expected=%s got=%s",
                where, __version__, req_version)
        return None

    # Command code for handling input.
    if req_command not in commands:
        pgn_log("%s: unknown command=%s", where, req_command)
        return None

    # Options to modify operation of the command.
    # WHY: argparse reports bad options by raising SystemExit, which
    # "except Exception" misses; uncaught, one bad request would end the server.
    try:
        args = argparser.parse_args(shlex.split(req_options))
    except (Exception, SystemExit) as e:
        pgn_log("%s: bad request options=%r error=%s", where, req_options, e)
        return None

    return Request(req_command, args, req_payload_type, req_payload)

def replay_pgn(pgn):
    """Return (game, board, last_move, last_fen) after PGN's mainline.

    PGN has its newlines escaped as the two characters backslash-n, as on the
    wire.  last_move is False when no move was played.  Raises ValueError
    when the PGN holds no game.
    """
    pgn = re.sub(r'\\n', '\n', pgn) + '\n\n'
    game = chess.pgn.read_game(io.StringIO(pgn))
    if game is None:
        raise ValueError('chess.pgn.read_game returned None')
    board = game.board()
    last_move = False
    last_fen = board.fen()
    for move in game.mainline_moves():
        last_move = move
        last_fen = board.fen()
        board.push(move)
    return game, board, last_move, last_fen

def read_request_lines(where):
    """Yield each non-blank line of stdin until EOF."""
    while True:
        input_str = sys.stdin.readline()

        # TODO: test readline and empty-line handling on Windows
        # Handle terminating characters and garbage.
        if len(input_str) == 0:
            pgn_log_verbose("%s: EOF received, shutting down", where)
            return
        if input_str == '\n':
            continue
        pgn_log_verbose("%s: request received len=%d", where, len(input_str))
        yield input_str

def listen():
    """
    Listen for messages on stdin and send response data on stdout.
    """

    argparser = generate_argparser()
    pgn_log_verbose("listen: entering request loop")

    for input_str in read_request_lines('listen'):
        request = parse_request(input_str, argparser, CALLBACKS, 'listen')
        if request is None:
            continue

        # :payload-type is for future extensibility, currently always :pgn
        if not request.payload_type == ':pgn':
            pgn_log("listen: unknown payload-type=%s", request.payload_type)
            continue

        # Build game board.
        try:
            game, board, last_move, last_fen = replay_pgn(request.payload)
        except Exception as e:
            pgn_log("listen: PGN parse error cmd=%s: %s\n%s",
                    request.command, e, traceback.format_exc())
            continue

        # Compute response.
        try:
            response = CALLBACKS[request.command](game, board, last_move, last_fen, request.args)
        except Exception as e:
            pgn_log("listen: callback error cmd=%s: %s\n%s",
                    request.command, e, traceback.format_exc())
            continue

        # Send response to client.
        if response:
            pgn_log_verbose("listen: sending response type=%s len=%d",
                            response.split()[0] if response else '-', len(response))
            print(f':version {__version__} {response}')
    cleanup()

###
### analysis mode
###
### A second server process, started with --analysis, streams engine
### analysis for the xwidget board.  Requests are answered asynchronously:
### each :analyze streams one :analysis line per completed depth, tagged
### with the request's -id, until the target depth or the next :analyze or
### :stop.  The id lets every reader drop updates of a superseded request.
###

# The settings of a board that has never saved any.
INITIAL_BOARD_CONFIG = {'analysis': False, 'lines': 3, 'depth': 20,
                        'bestMove': True, 'threats': False}

BOARD_CONFIG_RANGES = {'lines': (1, 5), 'depth': (1, 60)}

def check_board_range(key, value, what):
    """Return VALUE when it lies within BOARD_CONFIG_RANGES[KEY]; else raise ValueError naming WHAT."""
    low, high = BOARD_CONFIG_RANGES[key]
    if not low <= value <= high:
        raise ValueError(f'{what} must be within {low}..{high}, got {value}')
    return value

def validate_board_config(value):
    """Return VALUE as a board config dict; raise ValueError on any mismatch."""
    if not isinstance(value, dict):
        raise ValueError(f'board config must be an object, got {value!r}')
    if set(value) != set(INITIAL_BOARD_CONFIG):
        raise ValueError(f'board config keys must be {sorted(INITIAL_BOARD_CONFIG)}, got {sorted(value)}')
    for key, initial in INITIAL_BOARD_CONFIG.items():
        # WHY: bool is a subclass of int, so compare types exactly.
        if type(value[key]) is not type(initial):
            raise ValueError(f'board config {key!r} must be {type(initial).__name__}, got {value[key]!r}')
    for key in BOARD_CONFIG_RANGES:
        check_board_range(key, value[key], f'board config {key!r}')
    return dict(value)

def read_board_config(path):
    """Return the saved board config at PATH.

    A missing file means the board never saved settings, so the initial
    settings apply; a file that exists but is unreadable or invalid raises.
    """
    if not os.path.exists(path):
        return dict(INITIAL_BOARD_CONFIG)
    with open(path, encoding='utf-8') as f:
        return validate_board_config(json.load(f))

def write_board_config(path, config):
    """Validate CONFIG and save it at PATH, replacing the file atomically."""
    config = validate_board_config(config)
    directory = os.path.dirname(os.path.abspath(path))
    os.makedirs(directory, exist_ok=True)
    fd, tmp = tempfile.mkstemp(dir=directory, prefix='.pygn-board-config-')
    try:
        with os.fdopen(fd, 'w', encoding='utf-8') as f:
            json.dump(config, f, indent=2, sort_keys=True)
        os.replace(tmp, path)
    except BaseException:
        os.unlink(tmp)
        raise
    return config

def format_score(pov_score):
    """Return a score from White's point of view as {text, cp, mate}."""
    score = pov_score.white()
    if score.is_mate():
        mate = score.mate()
        return {'text': f'#{mate}' if mate >= 0 else f'#-{-mate}', 'cp': None, 'mate': mate}
    cp = score.score()
    return {'text': f'{cp / 100:+.2f}', 'cp': cp, 'mate': None}

def pv_moves(board, pv):
    """Return each move of PV from BOARD with its SAN, squares and resulting FEN."""
    b = board.copy(stack=False)
    moves = []
    for move in pv:
        san = b.san(move)
        b.push(move)
        moves.append({'san': san,
                      'from': chess.square_name(move.from_square),
                      'to': chess.square_name(move.to_square),
                      'fen': b.fen()})
    return moves

def line_payload(board, info):
    """Return one engine line of INFO (an analysis info dict) for the page."""
    return {'multipv': info.get('multipv', 1),
            'depth': info['depth'],
            'score': format_score(info['score']),
            'moves': pv_moves(board, info['pv'])}

class Analysis:
    """One cancellable streaming search of BOARD, run on its own thread.

    ON_UPDATE(depth, lines, done) is called with every line at each newly
    completed depth, and once more with done=True when the target depth is
    reached.  A stopped search reports nothing further.
    """

    def __init__(self, engine, board, depth, multipv, on_update, on_error):
        self.engine = engine
        self.board = board
        self.depth = depth
        self.multipv = min(multipv, board.legal_moves.count())
        self.on_update = on_update
        self.on_error = on_error
        self.stopped = threading.Event()
        self.lock = threading.Lock()
        self.search = None
        self.thread = threading.Thread(target=self.run, daemon=True)

    def start(self):
        self.thread.start()

    def stop(self):
        """Stop the search and wait for its thread; no update follows."""
        with self.lock:
            self.stopped.set()
            if self.search is not None:
                self.search.stop()
        self.thread.join()

    def run(self):
        try:
            self.search_and_report()
        except Exception as e:
            pgn_log("analysis: search failed: %s\n%s", e, traceback.format_exc())
            self.on_error(str(e))

    def search_and_report(self):
        if self.multipv == 0:
            # Checkmate or stalemate: nothing to search.
            self.on_update(0, [], True)
            return
        with self.lock:
            if self.stopped.is_set():
                return
            search = self.engine.analysis(self.board, chess.engine.Limit(depth=self.depth),
                                          multipv=self.multipv)
            self.search = search
        latest = {}
        reported_depth = 0
        with search:
            for info in search:
                if self.stopped.is_set():
                    return
                if not {'pv', 'depth', 'score'} <= info.keys():
                    continue
                latest[info.get('multipv', 1)] = info
                depth = info['depth']
                # A depth is complete once every line has reached it.
                if (depth > reported_depth and len(latest) == self.multipv and
                        all(i['depth'] >= depth for i in latest.values())):
                    reported_depth = depth
                    self.on_update(depth, self.snapshot(latest), False)
        if not self.stopped.is_set():
            self.on_update(reported_depth, self.snapshot(latest), True)

    def snapshot(self, latest):
        return [line_payload(self.board, latest[k]) for k in sorted(latest)]

class Analyzer:
    """Runs at most one analysis request at a time, streaming it through EMIT.

    EMIT(response_type, payload) sends one response line.  ENGINE_FOR(path,
    role) returns an engine; it is injectable so tests need no engine.
    """

    def __init__(self, emit, engine_for=instantiate_engine):
        self.emit = emit
        self.engine_for = engine_for
        self.analyses = []

    def stop_all(self):
        for analysis in self.analyses:
            analysis.stop()
        self.analyses = []

    def start(self, req_id, fen, lines, depth, threats, engine_path):
        self.stop_all()
        board = chess.Board(fen)

        def updater(kind):
            def on_update(reached, payload_lines, done):
                self.emit(':analysis', {'id': req_id, 'kind': kind, 'depth': reached,
                                        'targetDepth': depth, 'done': done,
                                        'lines': payload_lines})
            return on_update

        def on_error(message):
            self.emit(':analysis-error', {'id': req_id, 'message': message})

        analyses = [Analysis(self.engine_for(engine_path, 'lines'), board, depth, lines,
                             updater('lines'), on_error)]
        if threats:
            if board.is_check():
                # A null move is illegal in check: the side to move has no
                # threat to face beyond the check itself.
                self.emit(':analysis', {'id': req_id, 'kind': 'threat', 'depth': 0,
                                        'targetDepth': depth, 'done': True, 'lines': [],
                                        'reason': 'check'})
            else:
                threat_board = board.copy(stack=False)
                threat_board.push(chess.Move.null())
                analyses.append(Analysis(self.engine_for(engine_path, 'threat'), threat_board,
                                         depth, 1, updater('threat'), on_error))
        self.analyses = analyses
        for analysis in analyses:
            analysis.start()

ANALYSIS_COMMANDS = (':analyze', ':stop', ':config-get', ':config-set')

def generate_analysis_argparser():
    argparser = argparse.ArgumentParser()
    argparser.add_argument('-id', '--id', type=int, default=None,
                           help='request id echoed on every response line.')
    argparser.add_argument('-lines', '--lines', type=int, default=None,
                           help='number of engine lines (multipv).')
    argparser.add_argument('-depth', '--depth', type=int, default=None,
                           help='target search depth.')
    argparser.add_argument('-threats', '--threats', action='store_true',
                           help='also search the null move for threats.')
    argparser.add_argument('-engine', '--engine', type=str, default=None,
                           help='path to a UCI engine.')
    return argparser

def require_option(request, name):
    value = getattr(request.args, name)
    if value is None:
        raise ValueError(f'{request.command} needs -{name}')
    return value

def require_payload_type(request, payload_type):
    if request.payload_type != payload_type:
        raise ValueError(f'{request.command} needs payload type {payload_type}, got {request.payload_type}')

def handle_analysis_request(analyzer, config_path, request):
    """Carry out one analysis-mode REQUEST; raise on any bad request."""
    if request.command == ':analyze':
        require_payload_type(request, ':fen')
        lines = check_board_range('lines', require_option(request, 'lines'), '-lines')
        depth = check_board_range('depth', require_option(request, 'depth'), '-depth')
        analyzer.start(require_option(request, 'id'), request.payload, lines, depth,
                       request.args.threats, require_option(request, 'engine'))
    elif request.command == ':stop':
        analyzer.stop_all()
    elif request.command == ':config-get':
        analyzer.emit(':config', read_board_config(config_path))
    elif request.command == ':config-set':
        require_payload_type(request, ':json')
        analyzer.emit(':config', write_board_config(config_path, json.loads(request.payload)))
    else:
        raise ValueError(f'unknown analysis command {request.command}')

def make_emitter(out=None):
    """Return EMIT(response_type, payload), which prints one line per call.

    The search threads and the request loop all emit, so lines are written
    under one lock and flushed whole.
    """
    lock = threading.Lock()
    def emit(response_type, payload):
        line = f':version {__version__} {response_type} {json.dumps(payload)}'
        with lock:
            print(line, file=out or sys.stdout, flush=True)
    return emit

def analysis_listen(config_path):
    """Request loop of analysis mode."""
    argparser = generate_analysis_argparser()
    analyzer = Analyzer(make_emitter())
    pgn_log_verbose("analysis: entering request loop config=%s", config_path)
    for input_str in read_request_lines('analysis'):
        request = parse_request(input_str, argparser, ANALYSIS_COMMANDS, 'analysis')
        if request is None:
            continue
        try:
            handle_analysis_request(analyzer, config_path, request)
        except Exception as e:
            pgn_log("analysis: request failed cmd=%s id=%s: %s\n%s",
                    request.command, request.args.id, e, traceback.format_exc())
            analyzer.emit(':analysis-error', {'id': request.args.id, 'command': request.command,
                                              'message': str(e)})
    analyzer.stop_all()
    cleanup()

###
### argument processing
###

def generate_argparser():
    argparser = argparse.ArgumentParser()
    argparser.add_argument('-pixels', '--pixels',
                           metavar='PIXELS',
                           nargs=1,
                           type=int,
                           default=[400],
                           help='set pixel-per-side for the SVG board output. Default is 400.')
    argparser.add_argument('-board_format', '--board_format',
                           nargs=1,
                           type=str,
                           default=['svg'],
                           help='format for board output.  Default is "svg".')
    argparser.add_argument('-engine', '--engine',
                           nargs=1,
                           type=str,
                           default=['stockfish'],
                           help='set path to UCI engine for analysis. Default is "stockfish".')
    argparser.add_argument('-depth', '--depth',
                           type=int,
                           default=20,
                           help='set depth for depth-limited to UCI evaluations. Default is 20.')
    argparser.add_argument('-flipped', '--flipped',
                           action='store_true',
                           help='display board flipped (Black perspective).')
    return argparser

###
### main
###

if __name__ == '__main__':
    try:
        signal.signal(signal.SIGPIPE, signal.SIG_DFL)
    except:
        pass

    if len(sys.argv) > 1 and (sys.argv[1] == '-version' or sys.argv[1] == '--version'):
        print(__version__)
        sys.exit(0)

    # Parse startup arguments before entering the request loop.
    startup_parser = argparse.ArgumentParser(add_help=False)
    startup_parser.add_argument('-', dest='stdin_mode', action='store_true',
                                help='read requests from stdin (server mode)')
    startup_parser.add_argument('--log-file', dest='log_file', default=None,
                                metavar='PATH',
                                help='append [pygn-mode] log lines to PATH')
    startup_parser.add_argument('--debug', dest='debug', action='store_true',
                                help='enable DEBUG-level logging to stderr')
    startup_parser.add_argument('--analysis', dest='analysis', action='store_true',
                                help='serve streaming engine analysis for the board')
    startup_parser.add_argument('--config-file', dest='config_file', default=None,
                                metavar='PATH',
                                help='board settings file (analysis mode)')
    startup_args, _ = startup_parser.parse_known_args()
    if startup_args.analysis and not startup_args.config_file:
        startup_parser.error('--analysis needs --config-file')

    setup_logging(log_file=startup_args.log_file, debug=startup_args.debug)
    pgn_log("server starting version=%s interpreter=%s", __version__, sys.executable)

    atexit.register(cleanup)

    print(f'Server started.')
    pgn_log("server ready version=%s", __version__)

    if startup_args.analysis:
        analysis_listen(startup_args.config_file)
    else:
        listen()
    pgn_log("server exiting")

#
# Emacs
#
# Local Variables:
# coding: utf-8
# End:
#
# LocalWords:
#
