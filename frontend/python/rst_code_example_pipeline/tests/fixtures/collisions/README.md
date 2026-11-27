These source fixtures let tests forge the hashes stored in a
[CodeBlock](../../../src/rst_code_example_pipeline/blocks.py) while comparing
the actual body and accumulated files independently.
[public-hashes.json](public-hashes.json) supplies the deliberately equal stored
values. The functions that verify contents still calculate their own full
[SHA-512 digests](https://docs.python.org/3/library/hashlib.html#hashlib.sha512).

The program templates construct runtime output from separate arguments so an
output assertion cannot be satisfied by displayed source text. Static tool
proxies count actual compiler and chopper work while delegating to installed
tools. The startup hook reads collision configuration from environment data.
