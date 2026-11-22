`result.json` is explicit complete checking evidence, including quoted Unicode
version text, a command containing a newline, and distinct phase times.

The fixture helper supplies the block's public hashes and requested outcome.
Projection tests compare serialized output with standard JSON normalization of
the input evidence, rather than derive expectations from the production writer.
