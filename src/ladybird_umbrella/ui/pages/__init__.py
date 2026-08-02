"""NiceGUI page modules.

Importing this package registers every screen's `@ui.page` route, so
`ladybird_umbrella.ui.app` only needs to import this package once.

"""

from ladybird_umbrella.ui.pages import (  # noqa: F401
    datasets,
    evaluation,
    ingestion,
    modelling,
    preparation,
)
