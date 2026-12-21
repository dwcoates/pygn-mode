"""Pure-function tests for pygn_server.py; no subprocesses are started."""
import argparse
import io
import json
import os
import sys
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(__file__), '..'))
import chess.pgn
import pygn_server


def run(callback, pgn, *argv):
    """Replay PGN the way pygn_server.listen() does and call CALLBACK."""
    args = pygn_server.generate_argparser().parse_args(list(argv))
    game = chess.pgn.read_game(io.StringIO(pgn + '\n\n'))
    board = game.board()
    last_move, last_fen = False, board.fen()
    for move in game.mainline_moves():
        last_move, last_fen = move, board.fen()
        board.push(move)
    return callback(game, board, last_move, last_fen, args)


class BoardStateTest(unittest.TestCase):
    def payload(self, pgn, *argv):
        response = run(pygn_server.pgn_to_board_state_callback, pgn, *argv)
        prefix = ':board-state '
        self.assertTrue(response.startswith(prefix))
        self.assertNotIn('\n', response)
        return json.loads(response[len(prefix):])

    def test_after_moves(self):
        state = self.payload('1. e4 e5 2. Nf3 *')
        self.assertEqual(state['lastMove'], ['g1', 'f3'])
        self.assertEqual(state['flipped'], False)
        self.assertTrue(state['fen'].startswith('rnbqkbnr/pppp1ppp/8/4p3/4P3/5N2/'))

    def test_no_moves_has_null_last_move(self):
        state = self.payload('*')
        self.assertIsNone(state['lastMove'])
        self.assertTrue(state['fen'].startswith('rnbqkbnr/pppppppp/'))

    def test_flipped_flag(self):
        self.assertTrue(self.payload('1. e4 *', '-flipped')['flipped'])

    def test_castling_uses_king_squares(self):
        state = self.payload('1. e4 e5 2. Nf3 Nc6 3. Bc4 Bc5 4. O-O *')
        self.assertEqual(state['lastMove'], ['e1', 'g1'])


class BoardTextTest(unittest.TestCase):
    def test_text_board_is_default(self):
        self.assertTrue(run(pygn_server.pgn_to_board_callback, '*').startswith(':board-text '))

    def test_svg_format_is_rejected(self):
        self.assertIsNone(run(pygn_server.pgn_to_board_callback, '*', '-board_format', 'svg'))

    def test_pixels_option_is_gone(self):
        with self.assertRaises(SystemExit), contextlib_stderr():
            pygn_server.generate_argparser().parse_args(['-pixels', '400'])

    def test_state_command_registered(self):
        self.assertIs(pygn_server.CALLBACKS[':pgn-to-board-state'],
                      pygn_server.pgn_to_board_state_callback)

    def test_version(self):
        self.assertEqual(pygn_server.__version__, '0.7.0')


class contextlib_stderr:
    def __enter__(self):
        self.old, sys.stderr = sys.stderr, io.StringIO()
    def __exit__(self, *exc):
        sys.stderr = self.old
        return False


if __name__ == '__main__':
    unittest.main()
