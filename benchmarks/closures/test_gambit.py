"""Regression tests for the Gambit driver and mixed allocation metrics."""
import json
from contextlib import chdir
from pathlib import Path
from tempfile import TemporaryDirectory
import unittest
from unittest.mock import patch

import five
import gambit


class GambitTests(unittest.TestCase):
    @patch('gambit.command')
    def test_clock_and_allocation_windows(self, command):
        case = dict(name='fibfp', expected='(1.0 1.0)')
        def clock(marks):
            command.return_value = ('(1. 1.)', 'BENCH '+json.dumps(dict(ms=2, stamps=marks)))
        clock(list(range(72)))
        self.assertEqual(gambit.measure(case,False), ([1]*36,2))
        clock(list(range(71)))
        with self.assertRaisesRegex(ValueError, 'markers'):
            gambit.measure(case,False)
        command.return_value = ('(1. 1.)','#f64('+'10. -1. '*36+')')
        with self.assertRaisesRegex(ValueError, 'negative'):
            gambit.measure(case,True)
        command.return_value = ('\ufeff(1. 1.)','#f64('+'10. 10. '*36+')')
        self.assertEqual(gambit.measure(case,True),[0]*36)
        command.return_value = ('(1. 2.)','')
        with self.assertRaisesRegex(ValueError, 'Answer mismatch'):
            gambit.measure(case,True)

    @patch('gambit.command', return_value=('v1',''))
    @patch('gambit.measure')
    def test_resume_partial_timings(self, measure, command):
        with TemporaryDirectory() as work, chdir(work):
            root = Path(work)
            (root/'lib').mkdir()
            (root/'lib/libgambit.a').write_bytes(b'runtime')
            (root/'cases.json').write_text('[{"name":"one"}]')
            (root/'one.scm').write_text('(write 1)')
            (root/'one.wasm').write_bytes(b'wasm')
            def run(stage, names=()):
                gambit.run(root,root,stage,names)
            with self.assertRaisesRegex(ValueError,'Incomplete'):
                run('time')
            with patch('gambit.build',return_value=1):
                run('build')
            sample = ([1]*36,2)
            measure.side_effect = [sample,ValueError('bad answer'),sample,sample,[0]*36]
            run('time')
            with self.assertRaisesRegex(ValueError,'Retry time'):
                run('probe',['one'])
            run('time',['one'])
            run('probe')
            result = json.loads((root/'gambit.json').read_text())
            self.assertEqual(result['errors'],{})
            self.assertEqual(len(result['rows']['one']['batches_ms']),3)
            (root/'one.wasm').write_bytes(b'changed')
            with self.assertRaisesRegex(ValueError,'changed build'):
                run('probe')

    def test_static_runtime_and_missing_cases(self):
        names = ['left','right','missing']
        cases = [dict(name=n) for n in names]
        data = dict(node='v1',versions={},cases={n:{} for n in names},missing={})
        receipt = dict(versions=dict(node='v1',gambit='version'), rows={
            n:dict(bytes=200,build_ms=[7,12,10],v8_ms=[1,2,3],batches_ms=[list(range(1,37))]*3,
                   allocated_bytes=list(range(36))) for n in names},
            errors={'missing':dict(stage='build',detail='timeout')})
        with self.assertRaisesRegex(ValueError,'inputs'):
            five.include_gambit(data,cases,cases[:-1],receipt)
        five.include_gambit(data,cases,cases,receipt)
        shared,sums = five.totals(data,names,['gambit'])
        self.assertEqual(shared,names[:2])
        self.assertEqual(sums['gambit']['deployed'],400)
        self.assertEqual(sums['gambit']['allocated'],6)
        self.assertNotIn('objects',sums['gambit'])
        self.assertIn('timeout',data['missing']['missing']['gambit'])


    def test_bad_counter_retains_timings(self):
        cases = [dict(name='trial')]
        data = dict(node='v1',versions={},cases={'trial':{}},missing={})
        receipt = dict(versions=dict(node='v1'),rows={
            'trial':dict(bytes=200,build_ms=[7,12,10],v8_ms=[1,2,3],
                         batches_ms=[list(range(1,37))]*3,allocated_bytes=[1]*36)},
            errors={'trial':dict(stage='probe',detail='Invalid counter')})
        five.include_gambit(data,cases,cases,receipt)
        shared,sums = five.totals(data,['trial'],['gambit'])
        self.assertEqual(shared,['trial'])
        self.assertEqual(sums['gambit']['sustained'],30.5)
        self.assertNotIn('allocated',sums['gambit'])
        self.assertIn('Only allocated bytes',data['missing']['trial']['gambit'])


if __name__ == '__main__':
    unittest.main()
