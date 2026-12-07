This rendering fixture reuses the generic collision startup module and C body
input under `python/rst_code_example_pipeline/tests/`. Those files contain no
consumer-specific behavior. `collision_support.py` selects their source-tree
paths explicitly; the installed package has no dependency on its test helpers.

`conf.py` applies the process's data-configured public hash facade to the
renderer. `lesson.rst.in` constructs runtime output from separate arguments,
so a rendered output assertion cannot be satisfied by the displayed source.
