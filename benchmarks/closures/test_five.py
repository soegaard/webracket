"""Tests for the five-system measurement windows, coverage and module totals."""
import unittest
from unittest.mock import patch
import json

import five


def samples():
    return dict(batches_ms=[list(range(1,37))]*3, bytes=20,
                v8_ms=[1,2,3],build_ms=[7,12,10],objects=0)


class FiveTests(unittest.TestCase):
    def test_windows(self):
        row = samples()
        result = five.summarize(row)
        self.assertEqual([result[k] for k in ('short','first5','sustained','cumulative','build')],
                         [4,15,30.5,666,10])
        row['batches_ms'] = row['batches_ms'][:2]
        with self.assertRaises(ValueError):
            five.summarize(row)

    def test_shared_provider_and_missing_target(self):
        def row():
            r = samples()
            r['metrics'] = five.summarize(r)
            return r
        data = dict(web_runtime_bytes=100,bigloo_runtime_bytes=200, cases={
            'sum1':dict(web=dict(row(),provider='reader',provider_bytes=80),bigloo=row()),
            'read1':dict(web=dict(row(),provider='reader',provider_bytes=80),bigloo=row()),
            'unavailable':dict(web=row())})
        shared, sums = five.totals(data,data['cases'],['web','bigloo'])
        self.assertEqual(shared,['sum1','read1'])
        self.assertEqual(sums['web']['deployed'],220)
        self.assertEqual(sums['bigloo']['deployed'],240)
        self.assertEqual(sums['web']['objects'],0)
        self.assertEqual(five.totals(data,data['cases'],['web'])[1]['web']['deployed'],240)

    @patch('five.command')
    def test_clock_and_answers(self, run):
        case = dict(name='pidigits',expected='(3 1 4)')
        def response(output, marks):
            run.return_value = (output,'BENCH '+json.dumps(dict(
                modules=[dict(size=4,ms=1)]*2,stamps=marks)))
        response('(#z3 1 #z4)', list(range(72)))
        self.assertEqual(five.measure(case,'bigloo')['batches_ms'],[1]*36)
        response('(#z3 1 #z5)', list(range(72)))
        with self.assertRaisesRegex(ValueError,'Answer mismatch'):
            five.measure(case,'bigloo')
        response('(3 1 4)', list(range(70)))
        with self.assertRaisesRegex(ValueError,'72 clock'):
            five.measure(case,'bigloo')


if __name__ == '__main__':
    unittest.main()
