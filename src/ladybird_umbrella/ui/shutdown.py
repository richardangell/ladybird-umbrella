"""Functionality to shutdown the application."""

from typing import TYPE_CHECKING

from nicegui import app, ui

if TYPE_CHECKING:
    from nicegui.elements.label import Label


def shutdown_application(status: Label) -> None:
    """Shutdown the application.

    Args:
        status: The label used to show the application's status, updated to
            indicate shutdown before the application stops.

    """
    status.set_text("Status: Offline")
    ui.notify("Shutting down...", type="warning", position="top")
    app.shutdown()
