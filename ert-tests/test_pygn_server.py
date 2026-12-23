"""Pure-function tests for pygn_server.py; no subprocesses are started."""
import argparse
import io
import json
import os
import sys
import threading
import unittest

sys.path.insert(0, os.path.join(os.path.dirname(__file__), '..'))
import chess.pgn
import pygn_server


def run(callback, pgn, *argv):
    """Replay PGN the way pygn_server.listen() does and call CALLBACK."""
    args = pygn_server.generate_argparser().parse_args(list(argv))
    return callback(*pygn_server.replay_pgn(pgn), args)


class CapturedLog:
    """Collect pgn_log/pgn_log_verbose records instead of writing them."""
    def __enter__(self):
        self.records = []
        self.saved = pygn_server.pgn_log, pygn_server.pgn_log_verbose
        pygn_server.pgn_log = lambda msg, *a: self.records.append(msg % a)
        pygn_server.pgn_log_verbose = lambda msg, *a: None
        return self.records
    def __exit__(self, *exc):
        pygn_server.pgn_log, pygn_server.pgn_log_verbose = self.saved
        return False


class ParseRequestTest(unittest.TestCase):
    def parse(self, line, commands=(':pgn-to-fen',)):
        return pygn_server.parse_request(line, pygn_server.generate_argparser(),
                                         commands, 'test')

    def test_parses_a_request(self):
        v = pygn_server.__version__
        req = self.parse(f':version {v} :pgn-to-fen -flipped -- :pgn 1. e4 *\n')
        self.assertEqual(req.command, ':pgn-to-fen')
        self.assertTrue(req.args.flipped)
        self.assertEqual((req.payload_type, req.payload), (':pgn', '1. e4 *'))

    def test_rejections_are_logged(self):
        v = pygn_server.__version__
        cases = [
            ('garbage\n', 'could not parse'),
            (':version 0.0.1 :pgn-to-fen -- :pgn x\n', 'version mismatch'),
            (f':version {v} :nope -- :pgn x\n', 'unknown command=:nope'),
            (f':version {v} :pgn-to-fen -bogus -- :pgn x\n', 'bad request options'),
        ]
        for line, expected in cases:
            with self.subTest(expected=expected), CapturedLog() as log:
                with contextlib_stderr():
                    self.assertIsNone(self.parse(line))
                self.assertTrue(any(expected in r for r in log), log)


class ReplayPgnTest(unittest.TestCase):
    def test_unescapes_newlines_and_tracks_last_move(self):
        game, board, last_move, last_fen = pygn_server.replay_pgn('[Event "?"]\\n\\n1. e4 e5 *')
        self.assertEqual(game.headers['Event'], '?')
        self.assertEqual(last_move.uci(), 'e7e5')
        self.assertTrue(last_fen.startswith('rnbqkbnr/pppppppp/8/8/4P3/'))
        self.assertEqual(board.fullmove_number, 2)

    def test_no_moves(self):
        _game, board, last_move, last_fen = pygn_server.replay_pgn('*')
        self.assertIs(last_move, False)
        self.assertEqual(board.fen(), last_fen)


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


class BoardImageTest(unittest.TestCase):
    def test_text_board(self):
        self.assertTrue(run(pygn_server.pgn_to_board_callback, '*', '-board_format', 'text')
                        .startswith(':board-text '))

    def test_svg_board_is_default_and_one_line(self):
        response = run(pygn_server.pgn_to_board_callback, '1. e4 *', '-pixels', '250')
        self.assertTrue(response.startswith(':board-svg <svg'))
        self.assertIn('width="250"', response)
        self.assertNotIn('\n', response)

    def test_svg_board_honors_flipped(self):
        self.assertNotEqual(run(pygn_server.pgn_to_board_callback, '1. e4 *'),
                            run(pygn_server.pgn_to_board_callback, '1. e4 *', '-flipped'))

    def test_unknown_format_is_rejected_and_logged(self):
        with CapturedLog() as log:
            self.assertIsNone(run(pygn_server.pgn_to_board_callback, '*', '-board_format', 'png'))
        self.assertTrue(any('bad board_format value=png' in r for r in log))

    def test_state_command_registered(self):
        self.assertIs(pygn_server.CALLBACKS[':pgn-to-board-state'],
                      pygn_server.pgn_to_board_state_callback)

    def test_version(self):
        self.assertEqual(pygn_server.__version__, '0.7.0')


import shutil
import tempfile as _tempfile
import chess
import chess.engine


def info(depth, multipv, cp, *uci):
    return {'depth': depth, 'multipv': multipv,
            'score': chess.engine.PovScore(chess.engine.Cp(cp), chess.WHITE),
            'pv': [chess.Move.from_uci(u) for u in uci]}


class FakeSearch:
    """Stands in for chess.engine.SimpleAnalysisResult."""
    def __init__(self, infos, on_iter=None):
        self.infos, self.stopped, self.on_iter = infos, False, on_iter
        self.stop_called = threading.Event()
    def __enter__(self):
        return self
    def __exit__(self, *exc):
        return False
    def __iter__(self):
        for i in self.infos:
            if self.on_iter:
                self.on_iter(i)
            yield i
    def stop(self):
        self.stopped = True
        self.stop_called.set()


class FakeEngine:
    def __init__(self, infos=(), error=None, on_iter=None):
        self.infos, self.error, self.on_iter = list(infos), error, on_iter
        self.calls = []
    def analysis(self, board, limit, multipv):
        self.calls.append((board.fen(), limit.depth, multipv))
        if self.error:
            raise self.error
        self.search = FakeSearch(self.infos, self.on_iter)
        return self.search


def run_analysis(engine, board, depth, multipv):
    updates, errors = [], []
    a = pygn_server.Analysis(engine, board, depth, multipv,
                             lambda d, lines, done: updates.append((d, lines, done)),
                             errors.append)
    a.start()
    a.thread.join()
    return updates, errors


class AnalysisTest(unittest.TestCase):
    def test_reports_each_completed_depth_then_done(self):
        engine = FakeEngine([info(1, 1, 30, 'e2e4'), info(1, 2, 10, 'd2d4'),
                             info(2, 1, 25, 'e2e4', 'e7e5'),
                             {'depth': 2, 'multipv': 2, 'seldepth': 3},  # no pv: skipped
                             info(2, 2, 15, 'd2d4', 'd7d5')])
        updates, errors = run_analysis(engine, chess.Board(), 2, 2)
        self.assertEqual(errors, [])
        self.assertEqual([(d, done) for d, _l, done in updates], [(1, False), (2, False), (2, True)])
        lines = updates[1][1]
        self.assertEqual([l['multipv'] for l in lines], [1, 2])
        self.assertEqual([m['san'] for m in lines[0]['moves']], ['e4', 'e5'])
        self.assertEqual(lines[1]['score'], {'text': '+0.15', 'cp': 15, 'mate': None})
        self.assertEqual(engine.calls, [(chess.STARTING_FEN, 2, 2)])

    def test_multipv_is_capped_at_legal_moves(self):
        board = chess.Board('7k/8/8/8/8/8/8/K7 w - - 0 1')  # 3 legal king moves
        engine = FakeEngine([])
        run_analysis(engine, board, 5, 5)
        self.assertEqual(engine.calls[0][2], 3)

    def test_no_legal_moves_reports_done_without_searching(self):
        board = chess.Board('7k/5Q2/6K1/8/8/8/8/8 b - - 0 1')  # stalemate
        engine = FakeEngine([])
        updates, _ = run_analysis(engine, board, 5, 3)
        self.assertEqual(updates, [(0, [], True)])
        self.assertEqual(engine.calls, [])

    def test_engine_failure_is_logged_and_reported(self):
        engine = FakeEngine(error=chess.engine.EngineTerminatedError('engine died'))
        with CapturedLog() as log:
            updates, errors = run_analysis(engine, chess.Board(), 5, 1)
        self.assertEqual(updates, [])
        self.assertEqual(errors, ['engine died'])
        self.assertTrue(any('analysis: search failed: engine died' in r for r in log))

    def test_stop_ends_the_search_without_further_updates(self):
        updates, started, release = [], threading.Event(), threading.Event()
        def on_iter(_i):
            started.set()
            release.wait()
        engine = FakeEngine([info(1, 1, 0, 'e2e4'), info(2, 1, 0, 'e2e4')], on_iter=on_iter)
        a = pygn_server.Analysis(engine, chess.Board(), 2, 1,
                                 lambda d, l, done: updates.append(d), lambda m: None)
        a.start()
        started.wait()
        stopper = threading.Thread(target=a.stop)
        stopper.start()
        # WHY: the bound covers stop() reaching search.stop() on another
        # thread, measured well under 1 ms (2026-12-21); a hang fails the test.
        self.assertTrue(engine.search.stop_called.wait(timeout=1))
        release.set()
        stopper.join()
        self.assertTrue(a.stopped.is_set())
        self.assertEqual(updates, [])

    def test_stop_before_search_starts_never_searches(self):
        engine = FakeEngine([info(1, 1, 0, 'e2e4')])
        a = pygn_server.Analysis(engine, chess.Board(), 2, 1, lambda *x: None, lambda m: None)
        a.stopped.set()
        a.start()
        a.thread.join()
        self.assertEqual(engine.calls, [])


class FormatTest(unittest.TestCase):
    def test_format_score(self):
        P, C, M = chess.engine.PovScore, chess.engine.Cp, chess.engine.Mate
        self.assertEqual(pygn_server.format_score(P(C(-123), chess.WHITE))['text'], '-1.23')
        self.assertEqual(pygn_server.format_score(P(C(50), chess.BLACK))['cp'], -50)
        self.assertEqual(pygn_server.format_score(P(M(3), chess.WHITE)),
                         {'text': '#3', 'cp': None, 'mate': 3})
        self.assertEqual(pygn_server.format_score(P(M(2), chess.BLACK))['text'], '#-2')

    def test_pv_moves_leaves_board_untouched(self):
        board = chess.Board()
        moves = pygn_server.pv_moves(board, [chess.Move.from_uci('e2e4'), chess.Move.from_uci('e7e5')])
        self.assertEqual(board.fen(), chess.STARTING_FEN)
        self.assertEqual(moves[1]['from'], 'e7')
        self.assertEqual(moves[1]['to'], 'e5')
        self.assertTrue(moves[1]['fen'].startswith('rnbqkbnr/pppp1ppp/8/4p3/4P3/'))


def analysis_request(line):
    return pygn_server.parse_request(line + '\n', pygn_server.generate_analysis_argparser(),
                                     pygn_server.ANALYSIS_COMMANDS, 'test')


class AnalyzerTest(unittest.TestCase):
    def setUp(self):
        self.emitted = []
        self.engines = {}
        def engine_for(path, role):
            self.engines[(path, role)] = FakeEngine([info(1, 1, 0, 'e2e4')])
            return self.engines[(path, role)]
        self.analyzer = pygn_server.Analyzer(lambda t, p: self.emitted.append((t, p)), engine_for)
        self.dir = _tempfile.mkdtemp()
        self.config = os.path.join(self.dir, 'sub', 'board.json')

    def tearDown(self):
        self.analyzer.stop_all()
        shutil.rmtree(self.dir)

    def handle(self, line):
        pygn_server.handle_analysis_request(self.analyzer, self.config, analysis_request(line))

    def wait(self):
        for a in self.analyzer.analyses:
            a.thread.join()

    def test_analyze_streams_lines_tagged_with_the_id(self):
        v = pygn_server.__version__
        self.handle(f':version {v} :analyze -id 7 -lines 1 -depth 1 -engine sf -- :fen {chess.STARTING_FEN}')
        self.wait()
        self.assertEqual({p['id'] for _t, p in self.emitted}, {7})
        self.assertEqual(self.emitted[-1][1]['done'], True)
        self.assertEqual(list(self.engines), [('sf', 'lines')])

    def test_threats_search_the_null_move_on_their_own_engine(self):
        v = pygn_server.__version__
        self.handle(f':version {v} :analyze -id 1 -lines 1 -depth 1 -threats -engine sf -- :fen {chess.STARTING_FEN}')
        self.wait()
        threat_fen = self.engines[('sf', 'threat')].calls[0][0]
        self.assertTrue(threat_fen.startswith('rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR b'))
        self.assertIn('threat', {p['kind'] for _t, p in self.emitted})

    def test_threats_in_check_report_reason(self):
        v = pygn_server.__version__
        fen = 'rnb1kbnr/pppp1ppp/8/4p3/6Pq/5P2/PPPPP2P/RNBQKBNR w KQkq - 1 3'
        self.handle(f':version {v} :analyze -id 1 -lines 1 -depth 1 -threats -engine sf -- :fen {fen}')
        self.wait()
        threat = [p for _t, p in self.emitted if p['kind'] == 'threat']
        self.assertEqual(threat[0]['reason'], 'check')
        self.assertNotIn(('sf', 'threat'), self.engines)

    def test_a_new_analyze_stops_the_previous_one(self):
        v = pygn_server.__version__
        self.handle(f':version {v} :analyze -id 1 -lines 1 -depth 1 -engine sf -- :fen {chess.STARTING_FEN}')
        first = list(self.analyzer.analyses)
        self.handle(f':version {v} :analyze -id 2 -lines 1 -depth 1 -engine sf -- :fen {chess.STARTING_FEN}')
        self.assertTrue(all(a.stopped.is_set() for a in first))

    def test_stop(self):
        v = pygn_server.__version__
        self.handle(f':version {v} :analyze -id 1 -lines 1 -depth 1 -engine sf -- :fen {chess.STARTING_FEN}')
        analyses = list(self.analyzer.analyses)
        self.handle(f':version {v} :stop -- :none -')
        self.assertEqual(self.analyzer.analyses, [])
        self.assertTrue(all(a.stopped.is_set() for a in analyses))

    def test_bad_analyze_requests_raise(self):
        v = pygn_server.__version__
        fen = chess.STARTING_FEN
        cases = [
            (f':version {v} :analyze -id 1 -lines 1 -depth 1 -engine sf -- :pgn {fen}', 'payload type :fen'),
            (f':version {v} :analyze -lines 1 -depth 1 -engine sf -- :fen {fen}', 'needs -id'),
            (f':version {v} :analyze -id 1 -lines 6 -depth 1 -engine sf -- :fen {fen}', '-lines must be'),
            (f':version {v} :analyze -id 1 -lines 1 -depth 0 -engine sf -- :fen {fen}', '-depth must be'),
            (f':version {v} :analyze -id 1 -lines 1 -depth 1 -engine sf -- :fen not-a-fen', 'expected'),
        ]
        for line, message in cases:
            with self.subTest(message=message):
                with self.assertRaisesRegex(ValueError, message):
                    self.handle(line)

    def test_config_get_set_round_trip(self):
        v = pygn_server.__version__
        self.handle(f':version {v} :config-get -- :none -')
        self.assertEqual(self.emitted[-1], (':config', pygn_server.INITIAL_BOARD_CONFIG))
        new = dict(pygn_server.INITIAL_BOARD_CONFIG, lines=4, threats=True)
        self.handle(f':version {v} :config-set -- :json {json.dumps(new)}')
        self.assertEqual(self.emitted[-1], (':config', new))
        self.handle(f':version {v} :config-get -- :none -')
        self.assertEqual(self.emitted[-1], (':config', new))

    def test_config_set_rejects_bad_config_and_keeps_file(self):
        v = pygn_server.__version__
        good = dict(pygn_server.INITIAL_BOARD_CONFIG)
        self.handle(f':version {v} :config-set -- :json {json.dumps(good)}')
        for bad, message in [(dict(good, lines=9), 'within'), (dict(good, depth=True), 'must be int'),
                             ({'lines': 1}, 'keys'), ([], 'object')]:
            with self.subTest(message=message):
                with self.assertRaisesRegex(ValueError, message):
                    self.handle(f':version {v} :config-set -- :json {json.dumps(bad)}')
        self.assertEqual(pygn_server.read_board_config(self.config), good)

    def test_corrupt_config_file_raises(self):
        os.makedirs(os.path.dirname(self.config))
        with open(self.config, 'w') as f:
            f.write('{nope')
        with self.assertRaises(ValueError):
            pygn_server.read_board_config(self.config)


class CheckBoardRangeTest(unittest.TestCase):
    def test_bounds_are_inclusive(self):
        for key, (low, high) in pygn_server.BOARD_CONFIG_RANGES.items():
            with self.subTest(key=key):
                self.assertEqual(pygn_server.check_board_range(key, low, 'x'), low)
                self.assertEqual(pygn_server.check_board_range(key, high, 'x'), high)
                with self.assertRaisesRegex(ValueError, f'x must be within {low}..{high}'):
                    pygn_server.check_board_range(key, high + 1, 'x')

    def test_request_and_config_share_the_check(self):
        # Both entry points must reject the same out-of-range values.
        bad = dict(pygn_server.INITIAL_BOARD_CONFIG, lines=6)
        with self.assertRaisesRegex(ValueError, 'within 1..5'):
            pygn_server.validate_board_config(bad)


class EmitterTest(unittest.TestCase):
    def test_one_flushed_line_per_emit(self):
        out = io.StringIO()
        pygn_server.make_emitter(out)(':config', {'a': 1})
        self.assertEqual(out.getvalue(), f':version {pygn_server.__version__} :config {{"a": 1}}\n')


class contextlib_stderr:
    def __enter__(self):
        self.old, sys.stderr = sys.stderr, io.StringIO()
    def __exit__(self, *exc):
        sys.stderr = self.old
        return False


if __name__ == '__main__':
    unittest.main()
