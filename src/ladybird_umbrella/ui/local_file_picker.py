"""A dialog for picking a single file from the server's local filesystem.

Adapted from NiceGUI's documented `local_file_picker` example, trimmed to
single-file selection (no drive toggle) since the app only ever runs on the
user's own machine (see the Data Ingestion section of the design plan).
"""

from pathlib import Path

from nicegui import events, ui


class LocalFilePicker(ui.dialog):
    """A dialog that lists a directory's contents and lets the user pick a file."""

    def __init__(
        self,
        directory: str | Path,
        *,
        extensions: list[str] | None = None,
        upper_limit: str | Path | None = None,
        show_hidden_files: bool = False,
    ) -> None:
        """Create the picker rooted at `directory`.

        Args:
            directory: The directory to start browsing from.
            upper_limit: The highest directory the user may navigate to. When
                not given, defaults to `directory` itself.
            extensions: List of allowed file extensions. If `None`, all files are
                allowed. Extensions should include the leading dot, e.g. `[".csv"]`.
            show_hidden_files: Whether to list dotfiles and dot-directories.

        """
        super().__init__()
        self.path = Path(directory).expanduser().resolve()
        self.extensions = [ext.lower() for ext in extensions] if extensions else None
        self.upper_limit = (
            self.path
            if upper_limit is None
            else Path(upper_limit).expanduser().resolve()
        )
        self.show_hidden_files = show_hidden_files

        with self, ui.card():
            self.grid = (
                ui.aggrid(
                    {
                        "columnDefs": [{"field": "name", "headerName": "File"}],
                        "rowSelection": "single",
                    },
                    html_columns=[0],
                )
                .classes("w-96")
                .on("cellDoubleClicked", self.handle_double_click)
            )
            with ui.row().classes("w-full justify-end"):
                ui.button("Cancel", on_click=self.close).props("outline")

        self.update_grid()

    def update_grid(self) -> None:
        """Refresh the grid to show the current directory's contents."""
        paths = list(self.path.glob("*"))

        if not self.show_hidden_files:
            paths = [path for path in paths if not path.name.startswith(".")]

        if self.extensions:
            paths = [
                path
                for path in paths
                if path.is_dir() or path.suffix.lower() in self.extensions
            ]

        paths.sort(key=lambda path: path.name.lower())
        paths.sort(key=lambda path: not path.is_dir())

        rows = [
            {
                "name": f"\U0001f4c1 <strong>{path.name}</strong>"
                if path.is_dir()
                else path.name,
                "path": str(path),
            }
            for path in paths
        ]
        if self.path != self.upper_limit:
            rows.insert(
                0,
                {
                    "name": "\U0001f4c1 <strong>..</strong>",
                    "path": str(self.path.parent),
                },
            )
        self.grid.options["rowData"] = rows
        self.grid.update()

    async def handle_double_click(self, event: events.GenericEventArguments) -> None:
        """Navigate into a double-clicked directory, or submit a chosen file.

        Args:
            event: The AG Grid `cellDoubleClicked` event, whose `data.path`
                identifies the row that was double-clicked.

        """
        self.path = Path(event.args["data"]["path"])
        if self.path.is_dir():
            self.update_grid()
        else:
            self.submit([str(self.path)])
