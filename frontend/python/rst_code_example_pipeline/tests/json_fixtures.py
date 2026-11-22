"""Apply explicit JSON fixture edits without a production serializer."""

DELETE = object()


def replace_field(record, path, value):
    """Replace a nested field; an empty path replaces the whole record."""
    if not path:
        return value

    parent = record
    for component in path[:-1]:
        parent = parent[component]

    if value is DELETE:
        del parent[path[-1]]
    else:
        parent[path[-1]] = value

    return record
