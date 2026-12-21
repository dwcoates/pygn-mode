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
import json

import chess.pgn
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

def instantiate_engine(engine_path):
    if not engine_path in ENGINES:
        ENGINES[engine_path] = chess.engine.SimpleEngine.popen_uci(engine_path, timeout=None)
    try:
        ENGINES[engine_path].ping()
    except Exception:
        ENGINES[engine_path] = chess.engine.SimpleEngine.popen_uci(engine_path, timeout=None)
    return ENGINES[engine_path]

def cleanup():
    for e in ENGINES.values():
        try:
            e.quit()
        except:
            pass

def pgn_to_board_callback(_game,board,_last_move,_last_fen,args):
    if args.board_format[0] == 'text':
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
### argument processing
###

def generate_argparser():
    argparser = argparse.ArgumentParser()
    argparser.add_argument('-board_format', '--board_format',
                           nargs=1,
                           type=str,
                           default=['text'],
                           help='format for board output.  Default is "text".')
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
                           help='report the board as flipped (Black perspective).')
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
    startup_args, _ = startup_parser.parse_known_args()

    setup_logging(log_file=startup_args.log_file, debug=startup_args.debug)
    pgn_log("server starting version=%s interpreter=%s", __version__, sys.executable)

    atexit.register(cleanup)

    print(f'Server started.')
    pgn_log("server ready version=%s", __version__)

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
