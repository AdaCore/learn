#!/usr/bin/env python3
"""A configured fake tool with an adjacent identity and execution mode."""

import json
import os
from pathlib import Path
import sys


def main():
    executable = Path(sys.argv[0]).resolve()
    settings = json.loads(executable.with_name(executable.name + ".json").read_text())

    if sys.argv[1:] == ["--driver-compiler"]:
        os.execvpe("gcc", ["gcc", "--version"], os.environ)

    if settings["mode"] == "chop" and sys.argv[1:] != ["--version"]:
        sources = {
            "one.ads": "package One is end One;\n",
            "main.adb": "procedure Main is begin null; end Main;\n",
        }

        for name, content in sources.items():
            Path(name).write_text(content)
            print(name)
    else:
        print(settings["identity"])


if __name__ == "__main__":
    main()
