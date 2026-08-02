"""The `/modelling` screen (placeholder — not yet implemented)."""

from nicegui import ui

from ladybird_umbrella.ui.layout import page_frame


@ui.page("/modelling")
def modelling_page() -> None:
    """Render the (placeholder) modelling screen."""
    with page_frame("Modelling"):
        ui.label("Coming soon.")
