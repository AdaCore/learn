"""Read a removed source through a freshly opened catalog."""

import json
import sys
from rst_code_example_pipeline.catalog import Catalog

c = Catalog(sys.argv[1])
print(
    json.dumps(
        [
            c.sources([sys.argv[2]]),
            c.records(references=[sys.argv[3]]),
            c.result(sys.argv[3]),
            c.token(sys.argv[3]),
        ]
    )
)
