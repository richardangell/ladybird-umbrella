"""The `/datasets` screen (placeholder — not yet implemented)."""

from nicegui import ui

from ladybird_umbrella.core.registry import registry
from ladybird_umbrella.ui.layout import page_frame


@ui.page("/datasets")
def datasets_page() -> None:
    """Render the (placeholder) datasets screen."""
    with page_frame("Datasets"):
        _build_dataseets_screen()


def _build_dataseets_screen() -> None:
    """Build the datasets table."""
    datasets_table = ui.table(  # noqa: F841
        columns=[
            {"name": "name", "label": "Name", "field": "name"},
            {"name": "rows", "label": "Rows", "field": "rows"},
            {"name": "columns", "label": "Columns", "field": "columns"},
            {"name": "source", "label": "Source", "field": "source"},
        ],
        rows=_dataset_rows(),
        row_key="name",
    )


def _dataset_rows() -> list[dict[str, object]]:
    """Return the datasets table's rows from the current registry contents."""
    return [
        {
            "name": record.name,
            "rows": record.frame.height,
            "columns": record.frame.width,
            "source": record.source,
        }
        for record in (registry.get(name) for name in registry.names())
    ]
