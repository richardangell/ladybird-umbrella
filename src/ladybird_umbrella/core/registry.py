"""Process-level, in-memory registry of named datasets and their lineage.

A single module-level registry (not per-connection NiceGUI storage) holds every dataset
loaded or derived during the app process's lifetime, along with lineage (parent dataset
names and the operation that produced each derived dataset).

"""

import threading
from dataclasses import dataclass, field
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    import polars as pl

from ladybird_umbrella.core.exceptions import LadybirdUmbrellaError


@dataclass(frozen=True)
class DatasetRecord:
    """A single named dataset held in the registry, along with its lineage.

    Attributes:
        name: The dataset's unique name within the registry.
        frame: The underlying Polars DataFrame.
        source: A human-readable description of how the dataset was produced.
        parents: Names of parent datasets this one was derived from, if any.

    """

    name: str
    frame: pl.DataFrame
    source: str
    parents: tuple[str, ...] = field(default_factory=tuple)


class DatasetAlreadyExistsError(LadybirdUmbrellaError, KeyError):
    """Raised when registering a dataset name that is already in use."""

    def __init__(self, name: str) -> None:
        """Initialise the error with a friendly message.

        Args:
            name: The name of the dataset that already exists.

        """
        super().__init__(f"Dataset {name!r} already exists.")


class DatasetNotFoundError(LadybirdUmbrellaError, KeyError):
    """Raised when looking up a dataset name that isn't registered."""

    def __init__(self, name: str) -> None:
        """Initialise the error with a friendly message.

        Args:
            name: The name of the dataset that was not found.

        """
        super().__init__(f"Dataset {name!r} was not found.")


class DatasetRegistry:
    """Process-level, in-memory registry of named datasets and their lineage."""

    def __init__(self) -> None:
        """Create an empty registry."""
        self._datasets: dict[str, DatasetRecord] = {}
        self._lock = threading.Lock()

    def register(
        self,
        name: str,
        frame: pl.DataFrame,
        source: str,
        parents: tuple[str, ...] = (),
    ) -> DatasetRecord:
        """Add a new named dataset to the registry.

        Args:
            name: The unique name to register the dataset under.
            frame: The Polars DataFrame to store.
            source: A human-readable description of how the dataset was
                produced.
            parents: Names of parent datasets this one was derived from, if
                any.

        Returns:
            The newly created `DatasetRecord`.

        Raises:
            DatasetAlreadyExistsError: If `name` is already registered.

        """
        with self._lock:
            if name in self._datasets:
                raise DatasetAlreadyExistsError(name)
            record = DatasetRecord(
                name=name,
                frame=frame,
                source=source,
                parents=parents,
            )
            self._datasets[name] = record
            return record

    def get(self, name: str) -> DatasetRecord:
        """Look up a dataset by name.

        Args:
            name: The name of the dataset to look up.

        Returns:
            The matching `DatasetRecord`.

        Raises:
            DatasetNotFoundError: If `name` isn't registered.

        """
        try:
            return self._datasets[name]
        except KeyError:
            raise DatasetNotFoundError(name) from None

    def __contains__(self, name: str) -> bool:
        """Return whether a dataset named `name` is registered."""
        return name in self._datasets

    def names(self) -> list[str]:
        """Return the names of all currently registered datasets.

        Returns:
            A list of registered dataset names.

        """
        return list(self._datasets)

    def remove(self, name: str) -> None:
        """Remove a dataset from the registry, if present.

        Args:
            name: The name of the dataset to remove.

        """
        with self._lock:
            self._datasets.pop(name, None)

    def clear(self) -> None:
        """Remove all datasets from the registry."""
        with self._lock:
            self._datasets.clear()


# The process-global dataset registry used by ingestion, preparation, and the UI.
registry = DatasetRegistry()
