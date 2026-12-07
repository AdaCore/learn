"""Observe parsing and splitting performed by one real extraction invocation."""

from functools import wraps
import json
from pathlib import Path
import sys

from rst_code_example_pipeline import blocks, chop


def main():
    destination = Path(sys.argv.pop(1))
    counts = {"parse": 0, "manual": 0, "compiler": 0}

    def counted(name, function):
        @wraps(function)
        def call(*args, **kwargs):
            counts[name] += 1
            return function(*args, **kwargs)

        return call

    blocks.Block.get_blocks_from_rst = counted(
        "parse", blocks.Block.get_blocks_from_rst
    )
    chop.manual_chop = counted("manual", chop.manual_chop)
    chop.real_gnatchop = counted("compiler", chop.real_gnatchop)

    # Import after installing the observations because extraction binds chop
    # functions when its module loads.
    from rst_code_example_pipeline.cli.extract import main as extract

    try:
        extract()
    finally:
        destination.write_text(json.dumps(counts))


if __name__ == "__main__":
    main()
