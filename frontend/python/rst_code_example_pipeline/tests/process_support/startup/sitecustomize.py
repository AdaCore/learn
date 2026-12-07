"""Select an owned configured tool root in installed-command test children."""

import os

root = os.environ.get("PIPELINE_TEST_TOOLCHAIN_ROOT")
if root is not None:
    from rst_code_example_pipeline import toolchain_info

    toolchain_info.init_toolchain_info()
    toolchain_info.TOOLCHAIN_PATH["root"] = root

collision_configuration = os.environ.get("PIPELINE_TEST_PUBLIC_HASHES")
if collision_configuration is not None:
    import json

    from collision_hashes import install

    public_hashes = install(json.loads(collision_configuration))
