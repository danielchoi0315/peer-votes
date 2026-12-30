# SPDX-License-Identifier: Apache-2.0
"""Compare the same AI and reader decisions against diagnoses and three-response votes."""
import argparse
import csv
import json
from collections import defaultdict
from math import comb, fsum, prod, sqrt
from pathlib import Path
from typing import NamedTuple


class Counts(NamedTuple):
    n: int
    ai_correct: float
    reader_correct: float
    vote_correct: float
    ai_agrees: float
    reader_agrees: float


def vote(counts):
    """Probability of each vote outcome among all triples drawn without replacement."""
    n = sum(counts)
    if n < 3:
        raise ValueError("A vote needs three responses")
    # One answer per class gives each of the three diagnoses one third of a point.
    ties = prod(counts) / 3 if len(counts) == 3 else 0
    return [(comb(k, 3) + comb(k, 2) * (n - k) + ties) / comb(n, 3) for k in counts]


def score_case(diagnosis, ai, counts):
    """Average over every choice of one response and three other responses."""
    labels = range(len(counts))
    if len(counts) not in (2, 3) or diagnosis not in labels or ai not in labels:
        raise ValueError("Invalid class")
    n = sum(counts)
    if min(counts) < 0 or n < 4:
        raise ValueError("Need nonnegative counts and at least four responses per case")
    panel = vote(counts)  # The marginal distribution is uniform over all triples.
    agreement = 0.0
    for label, k in enumerate(counts):
        if k:
            remaining = list(counts)
            remaining[label] -= 1  # The individual response cannot vote on itself.
            agreement += (k / n) * vote(remaining)[label]
    return Counts(1, int(ai == diagnosis), counts[diagnosis] / n, panel[diagnosis],
                  panel[ai], agreement)


def combine(rows):
    return Counts(*(fsum(column) for column in zip(*rows)))


def summarize(groups):
    """Each row is a clinical class for binary tasks, or the full three-class series."""
    total = combine(groups.values())
    n, a, r, q, u, v = total
    result = dict(cases=int(n), clinical=100 * (a-r) / n, peer=100 * (u-v) / n,
                  change=100 * ((u-v) - (a-r)) / n, copy=100 * (q-v) / n)
    if 'all' in groups:
        return result
    neg, pos = groups[0], groups[1]
    positives = pos.vote_correct + neg.n - neg.vote_correct
    negatives = n - positives
    # Binary overlap: both-positive count = (yes A + yes B + matches - n) / 2.
    # Taking the AI-minus-reader difference cancels the common terms.
    def contribution(g, sign):
        return (g.ai_agrees - g.reader_agrees + sign * (g.ai_correct - g.reader_correct)) / 2
    tp = contribution(pos, 1)
    fp = contribution(neg, -1)
    expected = 100 * sum((2*g.vote_correct/g.n - 1) * (g.ai_correct - g.reader_correct)
                         for g in (pos, neg)) / n
    result.update(
        sensitivity=100 * (pos.ai_correct - pos.reader_correct) / pos.n,
        specificity=100 * (neg.ai_correct - neg.reader_correct) / neg.n,
        peer_on_clinical_positives=100 * (pos.ai_agrees - pos.reader_agrees) / pos.n,
        positive_agreement=100 * (tp+fp) / positives if positives else None,
        true_positive_part=100 * tp / positives if positives else None,
        false_positive_part=100 * fp / positives if positives else None,
        negative_agreement=100 * ((u-v) - (tp+fp)) / negatives if negatives else None,
        expected_peer=expected, peer_minus_expected=result['peer'] - expected)
    return result


def intervals(cases, groups, estimates):
    """Unadjusted paired intervals, clustering repeated cases by supplied group."""
    from scipy.stats import t
    totals = defaultdict(lambda: defaultdict(float))
    for cluster, label, row in cases:
        d = row.ai_correct - row.reader_correct
        h = row.ai_agrees - row.reader_agrees
        terms = dict(clinical=d, peer=h, change=h-d, copy=row.vote_correct-row.reader_agrees)
        if label != 'all':
            # Linearize the product of class means and its empirical weight together.
            g = groups[label]
            mean_d = (g.ai_correct - g.reader_correct) / g.n
            mean_s = 2 * g.vote_correct / g.n - 1
            linear = mean_s*d + mean_d*(2*row.vote_correct-1) - mean_s*mean_d
            terms.update(expected_peer=linear, peer_minus_expected=h-linear)
        for key, value in terms.items():
            totals[cluster][key] += 100*value - estimates[key]
    m = len(totals)
    if m < 2:
        raise ValueError("Intervals require at least two independent groups")
    factor = float(t.ppf(0.975, m-1)) * sqrt(m / (m-1)) / len(cases)
    out = {}
    for key in next(iter(totals.values())):
        margin = factor * sqrt(fsum(x[key]**2 for x in totals.values()))
        out[key] = [estimates[key]-margin, estimates[key]+margin]
    return out


def analyze(path, with_intervals=False):
    """Read a local CSV. Only summary statistics are returned."""
    with Path(path).open(encoding='utf-8-sig', newline='') as f:
        reader = csv.DictReader(f)
        fields = reader.fieldnames or []
        classes = 3 if 'n2' in fields else 2
        required = ['diagnosis', 'ai', 'n0', 'n1'] + (['n2'] if classes == 3 else [])
        if sorted(fields) not in [sorted(required), sorted(required + ['group'])]:
            raise ValueError("Expected diagnosis,ai,n0,n1 with optional n2 and group")
        if with_intervals and 'group' not in fields:
            raise ValueError("Provide a group column for clustered intervals")
        cases = []
        by_class = defaultdict(list)
        for i, record in enumerate(reader, 2):
            try:
                if None in record or any(not (x or '').strip() for x in record.values()):
                    raise ValueError
                y, ai, *counts = [int(record[k]) for k in required]
                row = score_case(y, ai, counts)
            except (TypeError, ValueError, OverflowError) as exc:
                raise ValueError(f"Check class codes and response counts at row {i}") from exc
            label = y if classes == 2 else 'all'
            cases.append((record.get('group', '').strip(), label, row))
            by_class[label].append(row)
    if not cases:
        raise ValueError("Empty input")
    if classes == 2 and len(by_class) < 2:
        raise ValueError("Provide cases from both clinical classes for a binary comparison")
    groups = {key: combine(rows) for key, rows in by_class.items()}
    result = summarize(groups)
    if with_intervals:
        result['ci95'] = intervals(cases, groups, result)
    return result


def paper():
    """Recalculate the paper's point estimates using aggregate matched counts."""
    tables = defaultdict(dict)
    with Path(__file__).with_name('paper_counts.csv').open(newline='', encoding='utf-8') as f:
        for row in csv.DictReader(f):
            label = row['class'] if row['class'] == 'all' else int(row['class'])
            task = tables[row['study']]
            if label in task:
                raise ValueError("Duplicate study and class")
            task[label] = Counts(*(float(row[k]) for k in Counts._fields))
    return {study: summarize(rows) for study, rows in tables.items()}


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('file', nargs='?', help='case CSV, otherwise use the paper counts')
    parser.add_argument('--intervals', action='store_true', help='needs group column and SciPy')
    parser.add_argument('--json', action='store_true', help='print all estimates at full precision')
    args = parser.parse_args()
    if args.intervals and not args.file:
        parser.error("Paper counts lack case-level information for intervals")
    try:
        output = {'Input': analyze(args.file, args.intervals)} if args.file else paper()
    except ImportError:
        parser.error("Install SciPy to use --intervals")
    except (ValueError, OSError, csv.Error) as exc:
        parser.error(str(exc))
    if args.json:
        print(json.dumps(output, indent=2, allow_nan=False))
    elif not args.file:
        print('AI minus reader in percentage points. Copy replaces AI with the diagnosis.\nChange = peer minus clinical.')
        print(f"{'Series':22} {'Cases':>6} {'Clinical':>10} {'Peer':>9} {'Change':>9} {'Copy':>9}")
        for name, x in output.items():
            print(f"{name:22} {x['cases']:6} {x['clinical']:+10.2f} {x['peer']:+9.2f}"
                  f" {x['change']:+9.2f} {x['copy']:+9.2f}")
        print('\nPositive agreement and the error benchmark (binary tasks only)')
        print(f"{'Series':22} {'Sensitivity':>12} {'Positive':>10} {'TP part':>9} {'FP part':>9} {'Residual':>10}")
        for name, x in output.items():
            if 'sensitivity' in x:
                print(f"{name:22} {x['sensitivity']:+12.2f} {x['positive_agreement']:+10.2f}"
                      f" {x['true_positive_part']:+9.2f} {x['false_positive_part']:+9.2f}"
                      f" {x['peer_minus_expected']:+10.2f}")
        print('TP and FP parts sum to the positive agreement gap before rounding.')
        print('Residual = observed peer gap minus expected peer gap. Use --json for all values.')
    else:
        print('AI minus reader, percentage points. Change = peer minus clinical.')
        for name, values in output.items():
            print(f"\n{name} ({values['cases']} cases)")
            for key, x in values.items():
                if key in ('cases', 'ci95'):
                    continue
                value = 'undefined' if x is None else f'{x:+.2f}'
                if key in values.get('ci95', {}):
                    lo, hi = values['ci95'][key]
                    value += f'  (95% CI {lo:+.2f} to {hi:+.2f})'
                print(f"  {key.replace('_', ' '):30} {value}")
