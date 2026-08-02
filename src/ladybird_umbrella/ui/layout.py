"""Shared page chrome: header and sidebar navigation used by every screen."""

from contextlib import contextmanager
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    from collections.abc import Generator

from nicegui import ui

from ladybird_umbrella.ui.shutdown import shutdown_application

_NAV_LINKS: tuple[tuple[str, str], ...] = (
    ("Data Ingestion", "/ingestion"),
    ("Datasets", "/datasets"),
    ("Data Preparation", "/preparation"),
    ("Modelling", "/modelling"),
    ("Evaluation", "/evaluation"),
)


@contextmanager
def page_frame(title: str) -> Generator[None]:
    """Render the shared header and sidebar, then yield for page content.

    Args:
        title: The heading shown at the top of the page's content area.

    Yields:
        None. Add the page's own content inside the `with` block.

    """
    with ui.header().classes("items-center justify-between"):
        ui.label("Predictive Modelling GUI").classes("text-lg font-bold")
        status = ui.label("Status: Running")
        ui.button(
            "shutdown",
            on_click=lambda: shutdown_application(status),
            icon="power_settings_new",
        ).props("color=negative")

    with ui.left_drawer().classes("bg-slate-50"):
        for label, path in _NAV_LINKS:
            ui.link(label, path).classes("block p-2")

    ui.label(title).classes("text-2xl font-bold mb-4")

    yield
