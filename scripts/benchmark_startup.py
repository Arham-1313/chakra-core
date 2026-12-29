"""Time fresh transpiler processes and fail on any change to the rendered bytes."""

import argparse
import base64
import subprocess
from pathlib import Path
from statistics import median
from time import perf_counter

ROOT = Path(__file__).resolve().parents[1]
PAGES = ROOT / 'src/test/resources/render-diff/XML'
RUNS = 10


def benchmark(binaries, page):
    args = ['--write-stdout', '-i', PAGES / page, '-c', ROOT / 'components.json',
            '-m', base64.b64encode(b'[]').decode()]
    timings = {name: [] for name in binaries}
    expected = None
    for run in range(RUNS):
        # Alternate which build runs first to balance cache and load effects.
        for name in (binaries if run % 2 == 0 else reversed(binaries)):
            binary = binaries[name]
            start = perf_counter()
            html = subprocess.check_output([binary, *args], cwd=binary.parent)
            timings[name].append((perf_counter() - start) * 1000)
            if expected is None:
                expected = html
            if not html or html != expected:
                raise SystemExit(f'{page}: empty or different HTML from {name} on run {run + 1}')

    before = median(timings['base'])
    after = median(timings['head'])
    print(f'{page} ({RUNS} runs each, identical HTML): median {before:.1f} ms -> '
          f'{after:.1f} ms ({(after / before - 1):+.1%})')


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('base', type=Path)
    parser.add_argument('head', type=Path)
    options = parser.parse_args()
    builds = {'base': options.base.resolve(), 'head': options.head.resolve()}
    for fixture in ('page.xml', 'Hindi/page.xml'):
        benchmark(builds, fixture)
