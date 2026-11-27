These fixtures define inventory inputs independently of the production writers.

[inventory-v1.json](inventory-v1.json) is a complete valid version 1 inventory
with one extracted example. [retained-inventory-v1.json](retained-inventory-v1.json)
contains only the ownership needed for later cleanup.
The loader substitutes `__SOURCE__` with the test's absolute document path.

[project-fingerprints.json](project-fingerprints.json) stores fixed
[SHA-512](https://docs.python.org/3/library/hashlib.html#hashlib.sha512)
expectations for empty, repeated,
reordered, older-schema, and separate-project inputs. Two vectors retain the same
record path while changing its record fingerprint. Tests consume the expected
values directly; they never derive them through production identity functions.

[legacy-block.json](legacy-block.json) explicitly describes the older block schema. Tests supply
its owner coordinates rather than create an old record by deleting fields from
a newly serialized block.

[inconsistent-record-identity.json](inconsistent-record-identity.json) changes the record digest to 128 zeroes
and supplies the SHA-512 project digest of the pair containing
`projects/Example/fixture/block_info.json` and that zero digest. Thus aggregate consistency cannot mask
missing validation of the record's actual declarations and files.
