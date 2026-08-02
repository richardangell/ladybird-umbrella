"""Base exception type for the package's own errors.

Every exception the package raises inherits from this exception, so callers can catch
anything the package can raise with a single `except LadybirdUmbrellaError:` clause.
Individual exceptions may additionally inherit from the most semantically appropriate
builtin (e.g. `KeyError` for a lookup failure) where that's a more natural fit for
callers.

"""


class LadybirdUmbrellaError(Exception):
    """Base class for all exceptions raised within the core subpackage."""
