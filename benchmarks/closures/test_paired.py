"""Regression tests for the WebRacket two-revision benchmark report."""

import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import paired


# process : float -> dict
#   Supply individually identifiable warmup, short and sustained observations.
def process(sustained):
    return dict(batches=[1, 2, 3, 4, 5] + [10] * 19 + [sustained] * 12, v8=2)


# receipt : list -> dict
#   Model one screened slowdown, one exact threshold and one stable allocation count.
def receipt(fresh):
    pair = dict(base=process(100), final=process(109))
    rows = [dict(base=process(100), final=process(value)) for value in fresh]
    profile = dict(cases=dict(sample=dict(objects=4, args=0, bytes=20)), runtime=50, providers=10)
    return dict(names=['sample'], baseline='Before', candidate='After', node='Node', racket='Racket',
                threshold=3, initial_count=4, repeat_count=16, initial=dict(sample=[pair] * 4),
                repeats=dict(sample=rows), compile=dict(sample=[[100, 103]] * 4),
                compile_repeats={}, profiles=dict(base=profile, final=profile))


class PairedTests(unittest.TestCase):
    def test_order_and_threshold(self):
        with patch.object(paired, 'run', return_value=process(1)):
            rows = paired.measure(Path('.'), {'a': {}, 'b': {}}, 4, 932)
        for group in rows.values():
            self.assertEqual(len(group), 4)
            for i in [0, 2]:
                self.assertEqual(list(group[i]), list(group[i+1])[::-1])
        self.assertFalse(paired.triggered([([100], [103])], 3))
        self.assertTrue(paired.triggered([([100], [103.0001])], 3))

    def test_recheck_selected_once_per_program(self):
        cases = [{'name': n} for n in ('both', 'one', 'stable')]
        stable = dict(base=process(100), final=process(100))
        both = dict(base=process(100), final=dict(process(110), v8=3))
        one = dict(base=process(100), final=dict(process(100), v8=3))
        rounds = dict(both=[both]*4, one=[one]*4, stable=[stable]*4)
        builds = dict(cases=cases, threshold=3, initial_count=4, repeat_count=16,
                      initial={}, repeats={}, racket='Racket',
                      baseline='abcdef123456', candidate='123456789abc')
        with tempfile.TemporaryDirectory() as folder:
            out = Path(folder)
            (out / 'builds.json').write_text(json.dumps(builds))
            with patch.object(paired, 'measure', side_effect=[rounds, {}]) as measure, \
                    patch.object(paired, 'profile_arm', return_value={}), \
                    patch.object(paired.subprocess, 'check_output', return_value='node'):
                result = paired.collect(out, None, None)
            self.assertEqual((result['baseline'], result['candidate']), ('abcdef123', '123456789'))
            self.assertEqual(measure.call_count, 2)
            self.assertEqual(measure.call_args_list[0].args[2], 4)
            self.assertEqual(measure.call_args_list[1].args[2], 16)
            self.assertEqual(list(measure.call_args_list[1].args[1]), ['both', 'one'])
            self.assertEqual(result['triggers']['both'], ['sustained', 'v8'])
            self.assertEqual(result['triggers']['one'], ['v8'])
            self.assertEqual(result['triggers']['stable'], [])

    def test_batch_windows(self):
        p = process(99)
        self.assertEqual(paired.samples(p, 'first5'), [15])
        self.assertEqual(paired.samples(p, 'short'), [3, 4, 5])
        self.assertEqual(paired.samples(p, 'sustained'), [99] * 12)

    def test_pairing_and_suite_totals(self):
        pairs = [([x, x], [2*x, 2*x]) for x in [1, 8, 2, 3]]
        opposite = [([2*x], [x]) for x in [1, 8, 2, 3]]
        row = paired.summarize([pairs, opposite])
        self.assertEqual((row['base'], row['final']), (7.5, 7.5))
        self.assertEqual((row['low'], row['high']), (0, 0))

    def test_recheck_uses_fresh_pairs_only(self):
        result = paired.report(receipt([90, 110] * 8))
        r = result['rows']['sample']
        self.assertEqual(r['sustained']['status'], 'Inconclusive')
        self.assertAlmostEqual(r['sustained']['pct'], 9)
        self.assertEqual(r['sustained']['repeat']['pct'], 0)
        self.assertNotIn('repeat', r['first5'])
        self.assertNotIn('repeat', r['compile'])
        self.assertEqual(r['args']['status'], 'Unchanged')
        self.assertNotIn('low', r['bytes'])
        self.assertEqual(result['totals']['combined']['base'], 80)
        with self.assertRaises(ValueError):
            paired.report(receipt([110] * 15))

    def test_confirmation_and_output(self):
        result = paired.report(receipt([105] * 16))
        r = result['rows']['sample']['sustained']
        self.assertEqual(r['status'], 'Confirmed')
        self.assertAlmostEqual(r['repeat']['low'], 5)
        self.assertAlmostEqual(r['repeat']['high'], 5)
        self.assertLess(r['adjusted'], .05)
        with tempfile.TemporaryDirectory() as folder:
            out = Path(folder)
            paired.publish(result, out)
            self.assertEqual(json.loads((out / 'summary.json').read_text()), result)
            self.assertNotIn('REPORT_JSON', (out / 'index.html').read_text())
            self.assertIn('repeat_low', (out / 'comparison.csv').read_text())

    def test_adjustment_and_sign_reversal(self):
        rows = [dict(p=.03, repeat=dict(low=1, high=2)),
                dict(p=.04, repeat=dict(low=1, high=2)),
                dict(p=1, repeat=dict(low=-3, high=-1))]
        paired.classify(rows)
        self.assertEqual([r['status'] for r in rows], ['Inconclusive', 'Inconclusive', 'Reversed'])
        self.assertAlmostEqual(rows[1]['adjusted'], .09)


if __name__ == '__main__':
    unittest.main()
