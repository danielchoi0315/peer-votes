# SPDX-License-Identifier: Apache-2.0
"""Run with python -m unittest -q. No source datasets required."""
import itertools
import tempfile
import unittest
from pathlib import Path

from peer_votes import analyze, paper, score_case, vote


class ScoringTests(unittest.TestCase):
    def test_roles(self):
        # Cross-check the formula with all choices of a reader and three other responses.
        for calls in ([0, 1, 1, 1], [0, 0, 0, 1, 1, 1], [0, 1, 2, 2], [0, 0, 1, 1, 2, 2]):
            labels = range(max(calls) + 1)
            counts = [calls.count(j) for j in labels]
            for y, a in itertools.product(labels, repeat=2):
                scores = []
                for i, r in enumerate(calls):
                    for triple in itertools.combinations(calls[:i] + calls[i+1:], 3):
                        winners = [k for k in labels if triple.count(k) == max(map(triple.count, labels))]
                        credit = [(j in winners) / len(winners) for j in (y, a, r)]
                        scores.append([1, a == y, r == y, *credit])
                expected = [sum(col) / len(scores) for col in zip(*scores)]
                for x, z in zip(score_case(y, a, counts), expected):
                    self.assertAlmostEqual(x, z)

    def test_example(self):
        result = analyze(Path(__file__).with_name('example.csv'))
        self.assertAlmostEqual(result['change'], -60)
        self.assertAlmostEqual(result['false_positive_part'], -45)
        self.assertAlmostEqual(result['true_positive_part'], 10)

    def test_paper(self):
        results = paper()
        self.assertEqual(len(results), 10)
        self.assertEqual(vote([1, 1, 1]), [1/3] * 3)
        skin = results['Biopsied skin']
        for key, value in [('clinical', 10.98), ('peer', -1.76), ('change', -12.74),
                           ('positive_agreement', -14.01), ('false_positive_part', -11.79)]:
            self.assertEqual(round(skin[key], 2), value)
        self.assertEqual(round(results['Gastric multicentre']['peer_minus_expected'], 2), -3.68)
        for x in results.values():
            self.assertAlmostEqual(x['peer'] - x['clinical'], x['change'])
            if 'positive_agreement' in x:
                self.assertAlmostEqual(x['true_positive_part'] + x['false_positive_part'],
                                       x['positive_agreement'])

    def test_missing_or_invalid(self):
        with tempfile.TemporaryDirectory() as folder:
            f = Path(folder) / 'input.csv'
            for line in ('1,0,1,2', '1,1,-1,5', '1,2,3,3', '1,,2,2', '1,1,2,3,5'):
                f.write_text('diagnosis,ai,n0,n1\n0,1,3,2\n' + line, encoding='utf-8')
                with self.assertRaises(ValueError):
                    analyze(f)
            f.write_text('diagnosis,ai,n0,n1\n0,0,5,0\n1,1,4,0\n', encoding='utf-8')
            self.assertIsNone(analyze(f)['positive_agreement'])
            with self.assertRaises(ValueError):
                analyze(f, True)


if __name__ == '__main__':
    unittest.main()
