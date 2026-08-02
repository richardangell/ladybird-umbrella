"""Unit tests for `ladybird_umbrella.core.ingest`."""

from collections.abc import Generator
from pathlib import Path

import polars as pl
import pytest

from ladybird_umbrella.core.ingest import (
    DatasetIngestionError,
    load_csv,
    load_parquet,
)
from ladybird_umbrella.core.registry import (
    DatasetAlreadyExistsError,
)
from ladybird_umbrella.core.registry import (
    registry as global_registry,
)


@pytest.fixture(autouse=True)
def clear_global_registry() -> Generator[None, None, None]:
    """Ingestion registers into the process-global registry; keep tests isolated."""
    global_registry.clear()
    yield
    global_registry.clear()


class TestLoadCsv:
    """Tests for `load_csv`."""

    def test_registers_dataset(self, tmp_path: Path) -> None:
        """Loading a CSV registers a dataset with the inferred name and frame."""
        csv_path = tmp_path / "raw.csv"
        csv_path.write_text("a,b\n1,2\n3,4\n")

        record = load_csv(csv_path)

        assert record.name == "raw"
        assert record.source == f"loaded from {csv_path}"
        assert record.frame.equals(pl.DataFrame({"a": [1, 3], "b": [2, 4]}))
        assert "raw" in global_registry

    def test_missing_file_raises_friendly_error(self, tmp_path: Path) -> None:
        """A missing file raises `DatasetIngestionError` with a friendly message."""
        missing_path = tmp_path / "does_not_exist.csv"

        with pytest.raises(DatasetIngestionError, match="File not found") as exc_info:
            load_csv(missing_path)

        assert isinstance(exc_info.value.detail, FileNotFoundError)

    def test_malformed_file_raises_friendly_error(self, tmp_path: Path) -> None:
        """A malformed file raises `DatasetIngestionError` with a friendly message."""
        csv_path = tmp_path / "malformed.csv"
        csv_path.write_text('a,b\n1,"unclosed quote\n')

        with pytest.raises(
            DatasetIngestionError,
            match=r"Could not read malformed.csv",
        ) as exc_info:
            load_csv(csv_path)

        assert isinstance(exc_info.value.detail, Exception)

    def test_duplicate_name_propagates_registry_error(self, tmp_path: Path) -> None:
        """Loading the same name twice propagates the registry's duplicate error."""
        csv_path = tmp_path / "raw.csv"
        csv_path.write_text("a\n1\n")
        load_csv(csv_path)

        with pytest.raises(
            DatasetAlreadyExistsError,
            match="Dataset 'raw' already exists",
        ):
            load_csv(csv_path)


class TestLoadParquet:
    """Tests for `load_parquet`."""

    def test_registers_dataset(self, tmp_path: Path) -> None:
        """Loading a Parquet file registers a dataset under the given name."""
        parquet_path = tmp_path / "raw.parquet"
        pl.DataFrame({"a": [1, 2]}).write_parquet(parquet_path)

        record = load_parquet(parquet_path, name="custom_name")

        assert record.name == "custom_name"
        assert record.frame.equals(pl.DataFrame({"a": [1, 2]}))
