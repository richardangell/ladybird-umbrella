"""Component tests for the `/ingestion` NiceGUI page."""

from collections.abc import Generator
from pathlib import Path

import polars as pl
import pytest
from nicegui.testing import User

from ladybird_umbrella.core.registry import registry
from ladybird_umbrella.ui import local_file_picker


@pytest.fixture(autouse=True)
def clear_registry() -> Generator[None, None, None]:
    """Ensure each test starts and ends with an empty dataset registry."""
    registry.clear()
    yield
    registry.clear()


def _fake_picker(path: Path) -> object:
    """Build a stand-in for `LocalFilePicker` that immediately returns `path`."""

    async def picker(*_args: object, **_kwargs: object) -> list[str]:
        """Return `path` as the (only) chosen file, without showing a dialog."""
        return [str(path)]

    return picker


class TestIngestionPage:
    """Tests for the data ingestion screen."""

    async def test_renders_form_controls(self, user: User) -> None:
        """The page shows the file-picker and load-dataset controls."""
        await user.open("/ingestion")

        await user.should_see("Choose file")
        await user.should_see("Load dataset")

    async def test_load_without_selection_warns(self, user: User) -> None:
        """Clicking 'Load dataset' with no file chosen shows a warning."""
        await user.open("/ingestion")

        user.find("Load dataset").click()

        await user.should_see("Choose a file first.")

    async def test_successful_load_shows_schema_and_table(
        self,
        user: User,
        monkeypatch: pytest.MonkeyPatch,
        tmp_path: Path,
    ) -> None:
        """A successful load displays the schema and updates the datasets table."""
        csv_path = tmp_path / "raw.csv"
        csv_path.write_text("a,b\n1,x\n2,y\n")
        monkeypatch.setattr(
            local_file_picker,
            "LocalFilePicker",
            _fake_picker(csv_path),
        )

        await user.open("/ingestion")
        user.find("Choose file").click()
        await user.should_see("raw.csv")
        user.find("Load dataset").click()

        await user.should_see("Schema for 'raw'")
        await user.should_see("Shape for 'raw'")
        await user.should_see("raw")

    async def test_loading_parquet_file_registers_dataset(
        self,
        user: User,
        monkeypatch: pytest.MonkeyPatch,
        tmp_path: Path,
    ) -> None:
        """Choosing a Parquet file loads it via the Parquet reader."""
        parquet_path = tmp_path / "raw.parquet"
        pl.DataFrame({"a": [1, 2], "b": ["x", "y"]}).write_parquet(parquet_path)
        monkeypatch.setattr(
            local_file_picker,
            "LocalFilePicker",
            _fake_picker(parquet_path),
        )

        await user.open("/ingestion")
        user.find("Choose file").click()
        await user.should_see("raw.parquet")
        user.find("Load dataset").click()

        await user.should_see("Schema for 'raw'")
        await user.should_see("Shape for 'raw'")

    async def test_custom_dataset_name_is_used_when_provided(
        self,
        user: User,
        monkeypatch: pytest.MonkeyPatch,
        tmp_path: Path,
    ) -> None:
        """A name typed into the dataset name field overrides the file stem."""
        csv_path = tmp_path / "raw.csv"
        csv_path.write_text("a\n1\n")
        monkeypatch.setattr(
            local_file_picker,
            "LocalFilePicker",
            _fake_picker(csv_path),
        )

        await user.open("/ingestion")
        user.find("Choose file").click()
        await user.should_see("raw.csv")
        user.find("Dataset name").clear().type("custom")
        user.find("Load dataset").click()

        await user.should_see("Schema for 'custom'")
        await user.should_not_see("Schema for 'raw'")

    async def test_duplicate_dataset_name_shows_error(
        self,
        user: User,
        monkeypatch: pytest.MonkeyPatch,
        tmp_path: Path,
    ) -> None:
        """Loading a second file under an in-use name shows a friendly error."""
        first_path = tmp_path / "raw.csv"
        first_path.write_text("a\n1\n")
        second_path = tmp_path / "other.csv"
        second_path.write_text("a\n2\n")
        monkeypatch.setattr(
            local_file_picker,
            "LocalFilePicker",
            _fake_picker(first_path),
        )

        await user.open("/ingestion")
        user.find("Choose file").click()
        await user.should_see("raw.csv")
        user.find("Load dataset").click()
        await user.should_see("Schema for 'raw'")

        monkeypatch.setattr(
            local_file_picker,
            "LocalFilePicker",
            _fake_picker(second_path),
        )
        user.find("Choose file").click()
        await user.should_see("other.csv")
        user.find("Dataset name").clear().type("raw")
        user.find("Load dataset").click()

        await user.should_see("Dataset 'raw' already exists.")
        await user.should_not_see("Show details")

    async def test_selecting_new_file_clears_previous_results(
        self,
        user: User,
        monkeypatch: pytest.MonkeyPatch,
        tmp_path: Path,
    ) -> None:
        """Picking a new file clears the previous load's schema and shape panels."""
        first_path = tmp_path / "raw.csv"
        first_path.write_text("a\n1\n")
        second_path = tmp_path / "other.csv"
        second_path.write_text("b\n2\n")
        monkeypatch.setattr(
            local_file_picker,
            "LocalFilePicker",
            _fake_picker(first_path),
        )

        await user.open("/ingestion")
        user.find("Choose file").click()
        await user.should_see("raw.csv")
        user.find("Load dataset").click()
        await user.should_see("Schema for 'raw'")

        monkeypatch.setattr(
            local_file_picker,
            "LocalFilePicker",
            _fake_picker(second_path),
        )
        user.find("Choose file").click()
        await user.should_see("other.csv")

        await user.should_not_see("Schema for 'raw'")
        await user.should_not_see("Shape for 'raw'")

    async def test_missing_file_shows_friendly_error(
        self,
        user: User,
        monkeypatch: pytest.MonkeyPatch,
        tmp_path: Path,
    ) -> None:
        """Choosing a since-deleted file shows a friendly, expandable error."""
        missing_path = tmp_path / "does_not_exist.csv"
        monkeypatch.setattr(
            local_file_picker,
            "LocalFilePicker",
            _fake_picker(missing_path),
        )

        await user.open("/ingestion")
        user.find("Choose file").click()
        await user.should_see("does_not_exist.csv")
        user.find("Load dataset").click()

        await user.should_see("File not found")
        await user.should_see("Show details")
