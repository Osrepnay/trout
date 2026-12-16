# feeds a bunch of fens into engine
# time this, used for performance tuning

import subprocess
import sys

engine = subprocess.Popen(
    [sys.argv[1]],
    bufsize=1,
    stdin=subprocess.PIPE,
    stdout=subprocess.PIPE,
    text=True,
)
engine.stdin.write("uci\n")

def read_until(file, satisfy_fn):
    while True:
        line = file.readline().strip()
        print(line)
        if satisfy_fn(line):
            break

read_until(engine.stdout, lambda x: x == "uciok")

for i, fen in enumerate(sys.stdin):
    if i % 10 == 0:
        print(f"{i}", file=sys.stderr)
    fen = fen[:fen.rfind(' ')]
    print(fen)
    engine.stdin.write(f"position fen {fen}\n")
    engine.stdin.write(f"go depth 7\n")
    read_until(engine.stdout, lambda x: x.startswith("bestmove"))

engine.terminate()
