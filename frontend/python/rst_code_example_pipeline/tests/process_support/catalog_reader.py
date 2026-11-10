"""Reopen catalog state in an independent Python process and print JSON."""

import argparse
import json

from rst_code_example_pipeline.catalog import Catalog


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument(
        "action", choices=["result", "filesystem", "project", "projection", "errors"]
    )
    parser.add_argument("root")
    parser.add_argument("arguments", nargs="*")
    options = parser.parse_args()
    store = Catalog(options.root)

    if options.action == "result":
        value = store.result(options.arguments[0])
    elif options.action == "filesystem":
        reference = options.arguments[0]
        value = [
            store.source_names(),
            store.records(references=[reference]),
            store.result(reference),
        ]
    elif options.action == "project":
        project, reference = options.arguments
        value = [
            store.sources()[0],
            store.records(projects=[project]),
            store.result(reference),
        ]
    elif options.action == "projection":
        reference, query_json = options.arguments
        query = json.loads(query_json)
        value = [
            store.result(reference),
            store.query_results(phase=query["phase"], version=query["version"]),
            store.unverified(query["phase"], query["version"]),
        ]
    else:
        value = store.errors()

    print(json.dumps(value))


if __name__ == "__main__":
    main()
