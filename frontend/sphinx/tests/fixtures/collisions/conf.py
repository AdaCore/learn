"""Configure the rendering fixture with the process's public collision hashes."""

from rst_code_example_pipeline import blocks
import widget_extension

widget_extension.hashlib = blocks.hashlib

extensions = ["widget_extension"]
project = "Collision rendering"
root_doc = "lesson"
epub_author = "Example"
epub_publisher = "Example"
epub_copyright = "Example"
epub_identifier = "body-identity"
