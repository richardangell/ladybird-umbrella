"""Unit tests for `ladybird_umbrella.core.registry`."""

import polars as pl
import pytest

from ladybird_umbrella.core.registry import (
    DatasetAlreadyExistsError,
    DatasetNotFoundError,
    DatasetRegistry,
)


@pytest.fixture
def registry() -> DatasetRegistry:
    """Provide a fresh `DatasetRegistry` instance for each test."""
    return DatasetRegistry()


class TestDatasetRegistry:
    """Tests for `DatasetRegistry`."""

    def test_register_and_get(self, registry: DatasetRegistry) -> None:
        """Registering a dataset makes it retrievable and listed by name."""
        frame = pl.DataFrame({"a": [1, 2]})

        record = registry.register("raw", frame, source="loaded from raw.csv")

        assert record.name == "raw"
        assert record.source == "loaded from raw.csv"
        assert record.parents == ()
        assert registry.get("raw") is record
        assert "raw" in registry
        assert registry.names() == ["raw"]

    def test_register_duplicate_name_raises(self, registry: DatasetRegistry) -> None:
        """Registering an already-used name raises `DatasetAlreadyExistsError`."""
        frame = pl.DataFrame({"a": [1]})
        registry.register("raw", frame, source="loaded from raw.csv")

        with pytest.raises(
            DatasetAlreadyExistsError,
            match="Dataset 'raw' already exists",
        ):
            registry.register("raw", frame, source="loaded from raw.csv")

    def test_get_missing_name_raises(self, registry: DatasetRegistry) -> None:
        """Looking up an unregistered name raises `DatasetNotFoundError`."""
        with pytest.raises(
            DatasetNotFoundError,
            match="Dataset 'missing' was not found",
        ):
            registry.get("missing")

    def test_lineage_records_parents(self, registry: DatasetRegistry) -> None:
        """A derived dataset's record stores its parent dataset names."""
        parent_frame = pl.DataFrame({"region": ["north", "south"]})
        registry.register("raw", parent_frame, source="loaded from raw.csv")

        derived_frame = parent_frame.filter(pl.col("region") == "north")
        record = registry.register(
            "raw_north",
            derived_frame,
            source="filtered from raw where region == 'north'",
            parents=("raw",),
        )

        assert record.parents == ("raw",)

    def test_remove_and_clear(self, registry: DatasetRegistry) -> None:
        """`remove` drops a single dataset; `clear` drops all of them."""
        registry.register("raw", pl.DataFrame({"a": [1]}), source="loaded from raw.csv")

        registry.remove("raw")
        assert "raw" not in registry

        registry.register("raw", pl.DataFrame({"a": [1]}), source="loaded from raw.csv")
        registry.clear()
        assert registry.names() == []
