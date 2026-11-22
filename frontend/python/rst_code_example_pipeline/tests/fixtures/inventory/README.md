These fixtures define inventory inputs independently of the production writers.

`inventory-v1.json` is a complete valid version 1 inventory with one occurrence.
`retained-inventory-v1.json` contains only the ownership needed for later cleanup.
The loader substitutes `__SOURCE__` with the test's absolute document path.

`project-fingerprints.json` stores fixed SHA-256 expectations for empty, repeated,
reordered, legacy, and separate-project inputs. Two vectors retain the same
occurrence while changing its record fingerprint. Tests consume the expected
values directly; they never derive them through production identity functions.

`legacy-block.json` explicitly describes the older block schema. Tests supply
its owner coordinates rather than create an old record by deleting fields from
a newly serialized block.

`inconsistent-record-identity.json` changes the record digest to 64 zeroes
and supplies the SHA-256 project digest of `[["aaaa…", "0000…"]]` with both
strings expanded to 64 characters. Thus aggregate consistency cannot mask
missing validation of the record's actual declarations and files.
