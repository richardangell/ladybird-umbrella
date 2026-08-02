"""The `/ingestion` screen: load CSV/Parquet files into the dataset registry."""

from pathlib import Path

from nicegui import run, ui

from ladybird_umbrella.core.ingest import DatasetIngestionError, load_csv, load_parquet
from ladybird_umbrella.core.registry import DatasetAlreadyExistsError, DatasetRecord

# LocalFilePicker is not imported directly to allow monkeypatching of the class in
# tests. Monkeypatching the class directly doesn't work because the class is imported
# into this module's namespace.
from ladybird_umbrella.ui import local_file_picker
from ladybird_umbrella.ui.layout import page_frame


@ui.page("/ingestion")
def ingestion_page() -> None:
    """Render the data ingestion screen."""
    with page_frame("Data Ingestion"):
        _build_ingestion_screen()


def _build_ingestion_screen() -> None:
    """Build the file-picker form, error/schema panels, and datasets table."""
    selected_path: dict[str, Path | None] = {"value": None}

    with ui.row().classes("w-full gap-8"):
        with ui.column():

            async def pick_file() -> None:
                """Open the local file picker and record the chosen path."""
                result = await local_file_picker.LocalFilePicker(
                    directory=Path.home(),
                    extensions=[".csv", ".parquet"],
                )
                if not result:
                    return
                path = Path(result[0])
                selected_path["value"] = path
                path_label.set_text(str(path))
                name_input.set_value(path.stem)
                error_panel.clear()
                schema_panel.clear()
                shape_panel.clear()

            ui.button("Choose file…", on_click=pick_file)

            path_label = ui.label("No file selected.")

            name_input = ui.input("Dataset name").classes("w-64")

            error_panel = ui.column()

            async def load_dataset() -> None:
                """Load the selected file and refresh the schema and datasets table."""
                error_panel.clear()
                schema_panel.clear()
                shape_panel.clear()

                path = selected_path["value"]
                if path is None:
                    ui.notify("Choose a file first.", type="warning")
                    return

                name = name_input.value or None
                loader = load_parquet if path.suffix.lower() == ".parquet" else load_csv
                try:
                    record = await run.io_bound(loader, path, name)
                except (DatasetIngestionError, DatasetAlreadyExistsError) as exc:
                    schema_panel.clear()
                    shape_panel.clear()
                    _show_error(error_panel, exc)
                    return

                if record is None:
                    ui.notify("Failed to load dataset.", type="negative")
                    return

                _show_schema(schema_panel, record)
                _show_shape(shape_panel, record)
                ui.notify(f"Loaded '{record.name}'.", type="positive")

            ui.button("Load dataset", on_click=load_dataset).props("color=primary")

        # Setting classes("flex-1 items-center") would center the the table how this
        # has been removed as there are mutliple objects taking up the space to the
        # right of the selection buttons.
        # flex-1 ensures the schema panel takes up all remaining horizontal space
        # and items-center centers the schema table within that space.
        shape_panel = ui.column()
        schema_panel = ui.column()


def _show_error(
    container: ui.column,
    exc: DatasetIngestionError | DatasetAlreadyExistsError,
) -> None:
    """Show a friendly error message with the underlying detail collapsed.

    Args:
        container: The column to render the error into.
        exc: The ingestion error to display.

    """
    with container:
        if isinstance(exc, DatasetIngestionError):
            ui.label(exc.message).classes("text-red-600")
            with ui.expansion("Show details"):
                ui.label(str(exc.detail)).style("white-space: pre-wrap")
        else:
            ui.label(str(exc)).classes("text-red-600")


def _show_schema(container: ui.column, record: DatasetRecord) -> None:
    """Show the newly loaded dataset's inferred, read-only schema.

    Args:
        container: The column to render the schema table into.
        record: The dataset record whose schema should be displayed.

    """
    with container:
        ui.label(f"Schema for '{record.name}'").classes("font-bold")
        ui.table(
            columns=[
                {"name": "column", "label": "Column", "field": "column"},
                {"name": "dtype", "label": "Type", "field": "dtype"},
            ],
            rows=[
                {"column": column, "dtype": str(dtype)}
                for column, dtype in record.frame.schema.items()
            ],
            row_key="column",
        )


def _show_shape(container: ui.column, record: DatasetRecord) -> None:
    """Show the newly loaded dataset's shape.

    Args:
        container: The column to render the shape information into.
        record: The dataset record whose shape should be displayed.

    """
    with container:
        ui.label(f"Shape for '{record.name}'").classes("font-bold")
        ui.table(
            columns=[
                {"name": "dimension", "label": "Dimension", "field": "dimension"},
                {"name": "size", "label": "Size", "field": "size"},
            ],
            rows=[
                {"dimension": dim, "size": size}
                for dim, size in zip(
                    ["rows", "columns"],
                    record.frame.shape,
                    strict=True,
                )
            ],
            row_key="dimension",
        )
