"""Read saved checking output for the documentation renderer.

[WidgetCodeDirective](widget_extension.py) uses [CodeBlockInfo](code_block_info.py)
to retrieve the logs belonging to one displayed example. This reader uses the
standalone pipeline's lookup API; it does not extract sources or run checks.
"""

from typing import Any, Dict
import glob

import os
import json

from rst_code_example_pipeline.identities import find_block_directory

class CodeBlockInfo():
    """Retrieve a displayed example's saved command output and block information.

    The [WidgetCodeDirective renderer](widget_extension.py) supplies the
    project's name, source document, source position, and `text_hash` of
    the current directive body.
    [find_block_directory()](../python/rst_code_example_pipeline/src/rst_code_example_pipeline/identities.py)
    must find exactly one saved record matching the supplied values before this
    object reads any output. Lookup verifies the complete saved inputs
    against `accumulated_text_hash`. When given `text_hash`, it also requires
    the saved `text` field to contain a string and compares the hash of its
    UTF-8 bytes with the supplied value. The renderer should use files from
    the current extraction and checking run.

    The SRC_TEST_DIR environment variable supplies the extracted build root and
    is captured during construction. Without it,
    [get_info()](code_block_info.py) returns an empty dictionary. This class
    only reads the stored data.
    """

    # Hard-coding directories:
    # - build directory
    # - base project directory
    base_project_dir = "projects"

    def __init__(self,
                 project_name : str,
                 filename : str,
                 line_number: int,
                 accumulated_text_hash_short: str | None,
                 text_hash: str | None = None):
        """Capture the build root and identify the requested example.

        Args:
            project_name (str): Dotted project name from the code declaration.
            filename (str): Original source document's filename. Relative
                paths are resolved by lookup from the current working directory.
            line_number (int): Zero-based line index in the original source
                document. A match requires line_start <= line_number < line_end.
            accumulated_text_hash_short (str, optional): Known public
                reference, or None to locate metadata by source position
                and any supplied text hash. The renderer supplies None and
                reads the reference from the matching metadata. Extraction
                calculates it from the complete example.
            text_hash (str, optional): Lowercase hexadecimal hash of the
                current UTF-8 directive body, including its trailing newline,
                using the pipeline's `CodeBlock.text_hash` convention.
                None omits the body comparison.
        """
        self.__project_name: str = project_name
        self.__filename: str = filename
        self.__line_number: int = line_number
        self.__accumulated_text_hash_short: str | None = accumulated_text_hash_short
        self.__text_hash: str | None = text_hash
        self.__src_test_data_dir = ""
        self.__data_available = False

        if 'SRC_TEST_DIR' in os.environ:
            self.__src_test_data_dir = os.environ['SRC_TEST_DIR']
            self.__data_available = True

    def __get_project_dir(self) -> str:
        return self.__project_name.replace(".", "/")

    def __get_code_block_dir(self) -> str | None:
        """Return the unique matching extracted directory as a string, or None.

        Delegates source, project, line-range, public reference, and optional
        `text_hash` matching to
        [find_block_directory()](../python/rst_code_example_pipeline/src/rst_code_example_pipeline/identities.py).
        If no readable record matches, or more than one matches, this method
        returns None.
        """
        directory = find_block_directory(
            self.__src_test_data_dir, self.__project_name, self.__filename,
            self.__line_number, self.__accumulated_text_hash_short,
            base_project_dir=self.base_project_dir,
            text_hash=self.__text_hash)
        return str(directory) if directory is not None else None

    def get_info(self) -> Dict[str, Any]:
        """Return saved log text and the matching block information for rendering.

        Returns:
            dict[str, Any]: For each .log file in the matched directory, the returned
            dictionary maps the filename without .log, such as build or run, to the
            file's text. The _metadata entry contains decoded block_info.json
            contents, or None if that file is absent.

            Without SRC_TEST_DIR, the method returns an empty dictionary. If
            lookup finds no unique record, including when no record matches the
            supplied `text_hash`, it returns only {'_metadata': None} and reads
            no logs.

        Note:
            File-reading and JSON-decoding errors after a match propagate. Lookup
            validates the saved input files against `accumulated_text_hash`
            and can compare the current body's `text_hash`. Refresh
            extraction and checking before building documentation after
            changes to preceding declarations or tool settings.
        """
        info : Dict[str, Any] = {}

        if not self.__data_available:
            return info

        code_block_dir = self.__get_code_block_dir()

        if code_block_dir is None:
            info['_metadata'] = None
            return info

        for logfile in glob.glob(code_block_dir + "/*.log"):
            with open(logfile) as f:
                content = f.read()
                log_type = os.path.splitext(os.path.basename(logfile))[0]
                info[log_type] = content

        block_info_json_file = code_block_dir + "/block_info.json"
        if os.path.isfile(block_info_json_file):
            with open(block_info_json_file, u'r') as f:
                block_info_json = json.load(f)
                info['_metadata'] = block_info_json
        else:
            info['_metadata'] = None

        self.__info = info

        return info
