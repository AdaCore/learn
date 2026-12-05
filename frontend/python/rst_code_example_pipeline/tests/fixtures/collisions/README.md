These source fixtures let tests forge the hashes stored in a
[CodeBlock](../../../src/rst_code_example_pipeline/blocks.py) while comparing
the actual body and accumulated files independently.
[public-hashes.json](public-hashes.json) supplies the deliberately equal stored
values. Lookup still recalculates `text_hash` and `accumulated_text_hash`
from the actual inputs it verifies.

The program templates construct runtime output from separate arguments so an
output assertion cannot be satisfied by displayed source text. Static tool
proxies count actual compiler and chopper work while delegating to installed
tools. The startup hook reads collision configuration from environment data.
