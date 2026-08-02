"""The `/evaluation` screen (placeholder — not yet implemented)."""

from nicegui import ui

from ladybird_umbrella.ui.layout import page_frame


@ui.page("/evaluation")
def evaluation_page() -> None:
    """Render the (placeholder) evaluation screen."""
    with page_frame("Evaluation"):
        ui.label("Coming soon.")
