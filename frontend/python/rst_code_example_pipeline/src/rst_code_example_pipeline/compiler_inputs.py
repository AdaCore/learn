"""Identify external configuration pragmas used by GNAT tools."""

import hashlib
from pathlib import Path


# GNAT accepts combinations such as -gnataec=FILE, as well as options for
# preprocessor data and source mappings. Unknown switches need a real check.
_LOCAL_SWITCHES = {
    "-g", "-gnata", "-gnatX", "-gnatW8", "-gnato23", "-gnateE",
    "-gnat83", "-gnat95", "-gnat05", "-gnat2005", "-gnat12", "-gnat2012",
    "-gnat2022",
}


def configuration_pragmas(switches: list[str]) -> dict[str, str]:
    """Hash explicit GNAT configuration files or reject an ambiguous path.

    GNAT accepts both -gnatec/path and -gnatec=/path. The chopper runs in a
    temporary directory and the builder may run the compiler in an object
    directory. Only an absolute filename identifies the same input for each.
    """
    inputs = {}
    for switch in switches:
        if switch.startswith("-gnatec"):
            path = Path(switch[len("-gnatec"):].removeprefix("="))
            if not path.is_absolute():
                raise ValueError("Relative configuration pragma filename")
            inputs[str(path)] = hashlib.sha256(path.read_bytes()).hexdigest()
        elif switch not in _LOCAL_SWITCHES:
            raise ValueError("Unidentified GNAT compiler option: " + switch)
    return inputs
