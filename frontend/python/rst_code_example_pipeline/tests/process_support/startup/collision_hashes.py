"""Inject stored block digests without changing content-verification hashing."""

import hashlib
from types import SimpleNamespace


class PublicDigest:
    def __init__(self, value):
        self.value = value

    def hexdigest(self):
        return self.value


def public_hashes(short_hash, long_hash):
    return SimpleNamespace(
        md5=lambda *args, **kwargs: PublicDigest(short_hash),
        sha512=lambda *args, **kwargs: PublicDigest(long_hash),
        sha256=hashlib.sha256,
    )


def install(configuration):
    from rst_code_example_pipeline import blocks

    facade = public_hashes(configuration["short"], configuration["long"])
    blocks.hashlib = facade
    return facade
