"""Data ingestion: load files from the local filesystem into the dataset registry."""

from pathlib import Path
from typing import Callable

import polars as pl

from ladybird_umbrella.core.exceptions import LadybirdUmbrellaError
from ladybird_umbrella.core.registry import (
    DatasetAlreadyExistsError,
    DatasetRecord,
    registry,
)


class DatasetIngestionError(LadybirdUmbrellaError):
    """Raised when a data file cannot be loaded into a dataset.

    Attributes:
        message: A short, user-friendly description of the failure.
        detail: The underlying exception that caused the failure.

    """

    def __init__(self, message: str, detail: Exception) -> None:
        """Initialise the error with a friendly message and the underlying detail.

        Args:
            message: A short, user-friendly description of the failure.
            detail: The underlying exception that caused the failure.

        """
        super().__init__(message)
        self.message = message
        self.detail = detail


def load_csv(path: str | Path, name: str | None = None) -> DatasetRecord:
    """Load a CSV file from the local filesystem into the dataset registry.

    Args:
        path: Path to the CSV file to load.
        name: The name to register the dataset under. Defaults to the
            file's stem if not given.

    Returns:
        The newly created `DatasetRecord`.

    Raises:
        DatasetIngestionError: If the file doesn't exist or can't be read.
        DatasetAlreadyExistsError: If the dataset name is already registered.

    """
    return _load(path, name, reader=pl.read_csv)


def load_parquet(path: str | Path, name: str | None = None) -> DatasetRecord:
    """Load a Parquet file from the local filesystem into the dataset registry.

    Args:
        path: Path to the Parquet file to load.
        name: The name to register the dataset under. Defaults to the
            file's stem if not given.

    Returns:
        The newly created `DatasetRecord`.

    Raises:
        DatasetIngestionError: If the file doesn't exist or can't be read.
        DatasetAlreadyExistsError: If the dataset name is already registered.

    """
    return _load(path, name, reader=pl.read_parquet)


def _load(
    path: str | Path,
    name: str | None,
    reader: Callable[[Path], pl.DataFrame],
) -> DatasetRecord:
    """Read `path` with `reader` and register the result under `name`.

    Checks if the dataset name already exists in the registry before loading the file.

    """
    path = Path(path)
    dataset_name = name or path.stem

    if not path.exists():
        msg = f"File not found: {path}"
        raise DatasetIngestionError(
            message=msg,
            detail=FileNotFoundError(str(path)),
        )

    if dataset_name in registry:
        raise DatasetAlreadyExistsError(name=dataset_name)

    try:
        frame = reader(path)
    except Exception as exc:
        msg = (
            f"Could not read {path.name} — the file may be malformed or "
            "use an unsupported encoding."
        )
        raise DatasetIngestionError(message=msg, detail=exc) from exc

    return registry.register(dataset_name, frame, source=f"loaded from {path}")
