"""The `/preparation` screen (placeholder — not yet implemented)."""

from nicegui import ui

from ladybird_umbrella.ui.layout import page_frame


@ui.page("/preparation")
def preparation_page() -> None:
    """Render the (placeholder) data preparation screen."""
    with page_frame("Data Preparation"):
        ui.label("Coming soon.")
