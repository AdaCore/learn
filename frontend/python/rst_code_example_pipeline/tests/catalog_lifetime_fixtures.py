"""Observe owner recreation and failed legacy cleanup in small explicit stages."""

import copy
import json
import os
import stat
from types import SimpleNamespace

from rst_code_example_pipeline import catalog, checks, constants, inventory

from .catalog_test_fixtures import OTHER_SOURCE_NAME, _evidence, _several_sources
from .inventory_helpers import BUILD_NAME, write_record
from .identity_helpers import LESSON_NAME

OBSOLETE_PROJECT = "Obsolete"
FOREIGN_PROJECT = "Foreign"


def publication_state(store, metadata):
    return (
        store.catalog.sources(),
        store.catalog_path.read_bytes(),
        store.path.read_bytes(),
        metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_bytes(),
    )


def warm_evidence_state(store, metadata):
    return (
        store.catalog_path.read_bytes(),
        store.catalog_path.stat().st_mtime_ns,
        metadata.with_name(constants.BLOCK_CHECKS_FILENAME).read_bytes(),
    )


def begin_owner_history(tmp_path, reused):
    store, values = _several_sources(tmp_path)
    target, unrelated = values[:2]
    stale = inventory.CheckSession(str(target.metadata))
    token = copy.deepcopy(stale.token)
    assert token is not None
    value = stale.load() if reused else checks.BlockCheck(**target.result)
    assert value is not None
    return SimpleNamespace(
        store=store,
        target=target,
        unrelated=unrelated,
        stale=stale,
        value=value,
        old_token=token,
        previous_token=token,
        reused=reused,
        stages=[],
        independent=copy.deepcopy(store.catalog.sources([str(unrelated.source)])),
        independent_result=store.catalog.result(unrelated.reference),
        independent_token=store.catalog.token(unrelated.reference),
    )


def retired_owner(case):
    target = case.target
    store = inventory.Inventory(case.store.root)
    store.remove_source(str(target.source))
    removed = catalog.Catalog(store.root)
    snapshot = SimpleNamespace(
        names=removed.source_names(),
        sources=removed.sources([str(target.source)]),
        records=removed.records(references=[target.reference]),
        token=removed.token(target.reference),
        result=removed.result(target.reference),
        result_references={row["reference"] for row in removed.query_results()},
        exported_sources=json.loads(store.path.read_text())["sources"],
        directory_exists=target.metadata.parent.exists(),
    )
    return store, snapshot


def publish_recreated_owner(case, cycle):
    store, removed = retired_owner(case)
    target = case.target
    reference, metadata, block = write_record(store.root, target.source)
    store = inventory.Inventory(store.root)
    store.replace_source(
        str(target.source),
        inventory.digest(target.source.read_bytes()),
        [reference],
        True,
    )
    current = inventory.CheckSession(str(metadata))
    assert current.token is not None
    assert current.catalog is not None

    if case.reused:
        current.catalog.publish(
            reference, target.result, current.token, target.result["fingerprint"]
        )
    else:
        fresh = _evidence(block, status=False, timestamp=900.0 + cycle)
        current.save(checks.BlockCheck(**fresh), fresh["fingerprint"])

    return store, removed, reference, metadata, current


def recreate_owner(case, cycle):
    store, removed, reference, metadata, current = publish_recreated_owner(case, cycle)
    committed = copy.deepcopy(store.catalog.result(reference))
    before = publication_state(store, metadata)
    error = None
    try:
        case.stale.save(case.value, case.value.fingerprint, reused=case.reused)
    except Exception as exception:
        error = exception

    stage = SimpleNamespace(
        removed=removed,
        reference=reference,
        metadata=metadata,
        token=current.token,
        prior_generation=case.previous_token["generation"],
        committed=committed,
        error=error,
        before=before,
        after=publication_state(store, metadata),
        result_after=store.catalog.result(reference),
        independent=store.catalog.sources([str(case.unrelated.source)]),
        independent_result=store.catalog.result(case.unrelated.reference),
        independent_token=store.catalog.token(case.unrelated.reference),
    )
    case.previous_token = current.token
    case.store = store
    case.stages.append(stage)


def bytes_and_times(paths):
    return {path: (path.read_bytes(), path.stat().st_mtime_ns) for path in paths}


def legacy_cleanup_case(tmp_path):
    source, other, root = (
        tmp_path / LESSON_NAME,
        tmp_path / OTHER_SOURCE_NAME,
        tmp_path / BUILD_NAME,
    )
    source.write_text("The source is now empty.\n")
    other.write_text("Unrelated legacy source.\n")
    reference, metadata, _ = write_record(
        root, source, project=OBSOLETE_PROJECT, legacy=True
    )
    foreign, foreign_metadata, _ = write_record(
        root, other, project=FOREIGN_PROJECT, legacy=True
    )
    store = inventory.Inventory(root)
    assert not store.catalog.exists
    assert store.sources == {}
    assert os.geteuid() != 0
    paths = [path for path in (root / "projects").rglob("*") if path.is_file()] + [
        source,
        other,
    ]
    return SimpleNamespace(
        source=source,
        root=root,
        store=store,
        reference=reference,
        metadata=metadata,
        foreign=foreign,
        foreign_metadata=foreign_metadata,
        paths=paths,
        before=bytes_and_times(paths),
        reached=[],
        error=None,
    )


def fail_first_cleanup(case, monkeypatch, publication_failure):
    original = catalog._atomic_json

    def denied_recovery_export(path, value):
        if value.get("sources", {}).get(str(case.source), {}).get("retained_records"):
            case.reached.append(path)
            raise OSError("recovery ledger compatible export denied")
        return original(path, value)

    mode = stat.S_IMODE(case.metadata.parent.stat().st_mode)
    case.metadata.parent.chmod(0o500)
    try:
        with monkeypatch.context() as patch:
            if publication_failure:
                patch.setattr(catalog, "_atomic_json", denied_recovery_export)
            try:
                case.store.replace_source(
                    str(case.source),
                    inventory.digest(case.source.read_bytes()),
                    [],
                    True,
                )
            except Exception as error:
                case.error = error
    finally:
        case.metadata.parent.chmod(mode)

    case.after_failure = bytes_and_times(case.paths)
    if publication_failure:
        case.store = inventory.Inventory(case.root)
    return case


def invalidate_legacy_cleanup(case):
    case.store.invalidate_source(str(case.source))
    current = inventory.Inventory(case.root)
    case.entry = copy.deepcopy(current.sources[str(case.source)])
    case.records = current.catalog.records(references=[case.reference])
    case.result = current.catalog.result(case.reference)
    case.foreign_records = current.catalog.records(references=[case.foreign])
    current.catalog.regenerate_exports()
    case.exported = json.loads(current.path.read_text())["sources"]
    case.stable = current.catalog.sources()
    current.invalidate_source(str(case.source))
    case.after_repeat = current.catalog.sources()
    case.store = current
    return case
