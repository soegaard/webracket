"""Fresh WebRacket receipts must never inherit stale measurements."""
import json
from pathlib import Path
from tempfile import TemporaryDirectory
import unittest
from unittest.mock import patch

import cached_comparison as cache
import five


class ReferenceTests(unittest.TestCase):
    def setUp(self):
        temporary = TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        cpu = patch.object(cache, 'cpu', return_value='CPU')
        cpu.start()
        self.addCleanup(cpu.stop)
        self.case = dict(name='demo', iterations=2, batches=36, expected='answer')
        self.source = self.root / 'demo.rkt'
        self.source.write_text('(demo)')
        header = dict(date='yesterday', revision='old', platform='host', racket='9', node='v26')
        self.reference = dict(header, versions=dict(gambit='4'), web_runtime_bytes=3,
                              cases=dict(demo=dict(iterations=2, web=dict(objects=19),
                                                   gambit=dict(bytes=20))))
        self.html = self.root / 'index.html'
        self.html.write_text('<script id="data" type="application/json">' +
                             json.dumps(self.reference) + '</script>')
        cache.pin(self.reference, [self.case], self.root, self.root)
        row = dict(workload=cache.workload(self.case, self.root), iterations=2,
                   build_ms=[1, 2, 3], batches_ms=[[1]*36]*3, v8_ms=[1, 2, 3],
                   wasm_bytes=10, provider='reader', counts={}, allocations=0)
        self.report = dict(header, cpu='CPU', cases=dict(demo=row), runtime_bytes=11,
                           provider_bytes=dict(reader=7))
        self.report.update(date='today', revision='new')

    def test_only_web_replaced(self):
        with patch('subprocess.run', side_effect=AssertionError('unexpected compiler')):
            result = cache.combine(self.report, self.root)
        self.assertEqual(result['reference']['date'], 'yesterday')
        self.assertEqual(result['revision'], 'new')
        self.assertEqual(result['cases']['demo']['gambit'], dict(bytes=20))
        _, totals = five.totals(result, ['demo'], ['web'])
        self.assertEqual(totals['web']['deployed'], 28)
        self.assertEqual(totals['web']['objects'], 0)
        with self.assertRaises(ValueError):
            cache.pin(result, [self.case], self.root, self.root)

    def test_workload_changes(self):
        for key in ('expected', 'batches', 'iterations'):
            self.assertNotEqual(cache.workload(dict(self.case, **{key: 99}), self.root),
                                cache.workload(self.case, self.root))
        self.source.write_text('(different)')
        self.report['cases']['demo']['workload'] = cache.workload(self.case, self.root)
        with self.assertRaisesRegex(ValueError, 'demo'):
            cache.combine(self.report, self.root)

    def test_environment_and_receipt(self):
        for key in ('node', 'racket', 'platform', 'cpu', 'cases'):
            with self.assertRaises(ValueError):
                cache.combine(dict(self.report, **{key: 'different'}), self.root)
        with patch.object(cache, 'adapters', return_value={}), self.assertRaises(ValueError):
            cache.combine(self.report, self.root)
        self.html.write_text(self.html.read_text().replace('yesterday', 'today'))
        with self.assertRaisesRegex(ValueError, 'measurements'):
            cache.combine(self.report, self.root)

    def test_paired_rounds_require_complete_receipt(self):
        self.report['rounds'] = 4
        with self.assertRaisesRegex(ValueError, 'timing'):
            cache.combine(self.report, self.root)
        row = self.report['cases']['demo']
        for field in ('build_ms', 'batches_ms', 'v8_ms'):
            row[field].append(row[field][-1])
        self.assertEqual(cache.combine(self.report, self.root)['cases']['demo']['web']
                         ['metrics']['build'], 2.5)
