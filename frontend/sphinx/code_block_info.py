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
    project's name, source document, source position, and block-text digest.
    [find_block_directory()](../python/rst_code_example_pipeline/src/rst_code_example_pipeline/identities.py)
    must find exactly one saved record matching those values before this
    object reads any output. That lookup distinguishes repeated block text;
    it does not establish that extraction or checking is up to date.

    The SRC_TEST_DIR environment variable supplies the extracted build root
    and is captured during construction. Without it,
    [get_info()](code_block_info.py) returns an empty dictionary. This class only reads the stored data.
    """

    # Hard-coding directories:
    # - build directory
    # - base project directory
    base_project_dir = "projects"

    def __init__(self,
                 project_name : str,
                 filename : str,
                 line_number: int,
                 text_hash_short: str,
                 text_sha256: str | None = None):
        """Capture the build root and identify the example whose output is requested.

        Args:
            project_name (str): Dotted project name from the code declaration.
            filename (str): Original source document's filename. Relative
                paths are resolved by lookup from the current working directory.
            line_number (int): Zero-based line index in the original source
                document. A match requires line_start <= line_number < line_end.
            text_hash_short (str): Block-text digest used for the directory
                prefix and stored block comparison.
        """
        self.__project_name: str = project_name
        self.__filename: str = filename
        self.__line_number: int = line_number
        self.__text_hash_short: str = text_hash_short
        self.__text_sha256: str | None = text_sha256
        self.__src_test_data_dir = ""
        self.__data_available = False

        if 'SRC_TEST_DIR' in os.environ:
            self.__src_test_data_dir = os.environ['SRC_TEST_DIR']
            self.__data_available = True

    def __get_project_dir(self) -> str:
        return self.__project_name.replace(".", "/")

    def __get_code_block_dir(self) -> str | None:
        """Return the unique matching extracted directory as a string, or None.

        Delegates source, project, line-range, and text-digest matching to
        [find_block_directory()](../python/rst_code_example_pipeline/src/rst_code_example_pipeline/identities.py).
        If no readable record matches, or more than one matches, this method
        returns None.
        """
        directory = find_block_directory(
            self.__src_test_data_dir, self.__project_name, self.__filename,
            self.__line_number, self.__text_hash_short,
            base_project_dir=self.base_project_dir,
            text_sha256=self.__text_sha256)
        return str(directory) if directory is not None else None

    def get_info(self) -> Dict[str, Any]:
        """Return saved log text and the matching block information for rendering.

        Returns:
            dict[str, Any]: For each .log file in the matched directory, the
            returned dictionary maps the filename without .log, such as build
            or run, to the file's text. The _metadata entry contains decoded
            block_info.json contents, or None
            if that file is absent. Without SRC_TEST_DIR, this method returns
            an empty dictionary. If lookup finds no unique record, this method
            returns only {'_metadata': None} and reads no logs.

        Note:
            File-reading and JSON-decoding errors after a match propagate.
            This method does not consult saved phase statuses or validate
            that logs reflect the current displayed source.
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
