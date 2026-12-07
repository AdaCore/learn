"""Read a reference and its result through a freshly opened catalog."""

import json
import sys
from rst_code_example_pipeline.catalog import Catalog

c = Catalog(sys.argv[1])
print(json.dumps([c.records(references=[sys.argv[2]]), c.result(sys.argv[2])]))
