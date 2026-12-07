These fixtures define inventory inputs independently of the production writers.

[inventory-v1.json](inventory-v1.json) is a complete valid version 1 inventory
with one extracted example. [retained-inventory-v1.json](retained-inventory-v1.json)
contains only the ownership needed for later cleanup.
The loader substitutes `__SOURCE__` with the test's absolute document path.

[project-fingerprints.json](project-fingerprints.json) stores expected project
fingerprints for empty, repeated, reordered, older-schema, and separate-project
inputs. Two vectors retain the same record path while changing its record
fingerprint. Tests read the fixed values directly.

[legacy-block.json](legacy-block.json) explicitly describes the older block schema. Tests supply
its owner coordinates rather than create an old record by deleting fields from
a newly serialized block.

[inconsistent-record-identity.json](inconsistent-record-identity.json)
sets the record fingerprint to 128 zeroes and supplies the matching project
fingerprint for the pair containing `projects/Example/fixture/block_info.json`
and that value. Tests use this pair to check that validation still compares
the record fingerprint with its declarations and file hashes.
