"""Produce observable stdout and stderr, then return the requested status."""

import sys

print("observed standard output", flush=True)
print("observed standard error", file=sys.stderr, flush=True)
raise SystemExit(int(sys.argv[1]))
