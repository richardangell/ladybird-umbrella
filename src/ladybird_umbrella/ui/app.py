"""Application entry point: registers page routes and starts the NiceGUI server."""

from nicegui import ui

from ladybird_umbrella.ui import pages  # noqa: F401  (registers page routes)


@ui.page("/")
def index_page() -> None:
    """Redirect the root path to the data ingestion screen."""
    ui.navigate.to("/ingestion")


def main() -> None:
    """Start the NiceGUI server for the Predictive Modelling GUI.

    `reload` is disabled because auto-reload relies on re-executing the
    original `__main__` script via multiprocessing, which doesn't work when
    the app is started via the installed `modelling-gui` console script
    rather than `python app.py` directly.
    """
    ui.run(title="Predictive Modelling GUI", reload=False)


if __name__ in {"__main__", "__mp_main__"}:
    main()
