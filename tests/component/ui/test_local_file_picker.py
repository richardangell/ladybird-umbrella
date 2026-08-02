"""Component tests for the `LocalFilePicker` local-filesystem picker dialog."""

from pathlib import Path

import pytest
from nicegui import events
from nicegui.testing import User

from ladybird_umbrella.ui.local_file_picker import LocalFilePicker


class TestLocalFilePicker:
    """Tests for `LocalFilePicker`'s directory-listing and navigation logic."""

    async def test_lists_visible_entries_with_directories_first(
        self,
        user: User,
        tmp_path: Path,
    ) -> None:
        """Hidden entries are skipped and directories sort before files."""
        (tmp_path / "b_file.csv").write_text("a\n1\n")
        (tmp_path / "a_dir").mkdir()
        (tmp_path / ".hidden").write_text("secret")

        await user.open("/ingestion")
        with user:
            picker = LocalFilePicker(tmp_path)

        paths = [row["path"] for row in picker.grid.options["rowData"]]
        assert paths == [str(tmp_path / "a_dir"), str(tmp_path / "b_file.csv")]

    async def test_double_click_on_directory_navigates_into_it(
        self,
        user: User,
        tmp_path: Path,
    ) -> None:
        """Double-clicking a directory row updates the picker's current path."""
        sub_dir = tmp_path / "sub"
        sub_dir.mkdir()

        await user.open("/ingestion")
        with user:
            picker = LocalFilePicker(tmp_path)
            event = events.GenericEventArguments(
                sender=picker.grid,
                client=picker.grid.client,
                args={"data": {"path": str(sub_dir)}},
            )
            await picker.handle_double_click(event)

        assert picker.path == sub_dir
        assert not picker.submitted.is_set()

    async def test_double_click_on_file_submits_its_path(
        self,
        user: User,
        monkeypatch: pytest.MonkeyPatch,
        tmp_path: Path,
    ) -> None:
        """Double-clicking a file row submits exactly that file's path."""
        file_path = tmp_path / "data.csv"
        file_path.write_text("a\n1\n")
        submitted: list[object] = []

        await user.open("/ingestion")
        with user:
            picker = LocalFilePicker(tmp_path)
            monkeypatch.setattr(picker, "submit", submitted.append)
            event = events.GenericEventArguments(
                sender=picker.grid,
                client=picker.grid.client,
                args={"data": {"path": str(file_path)}},
            )
            await picker.handle_double_click(event)

        assert submitted == [[str(file_path)]]

    async def test_extensions_filter_only_shows_matching_files(
        self,
        user: User,
        tmp_path: Path,
    ) -> None:
        """Only files whose suffix is in `extensions` are listed; dirs always show."""
        (tmp_path / "data.csv").write_text("a\n1\n")
        (tmp_path / "notes.txt").write_text("hello")
        (tmp_path / "a_dir").mkdir()

        await user.open("/ingestion")
        with user:
            picker = LocalFilePicker(tmp_path, extensions=[".csv"])

        paths = [row["path"] for row in picker.grid.options["rowData"]]
        assert paths == [str(tmp_path / "a_dir"), str(tmp_path / "data.csv")]

    async def test_extensions_filter_is_case_insensitive(
        self,
        user: User,
        tmp_path: Path,
    ) -> None:
        """Extension matching ignores case in both the filter and the suffix."""
        (tmp_path / "DATA.CSV").write_text("a\n1\n")
        (tmp_path / "notes.txt").write_text("hello")

        await user.open("/ingestion")
        with user:
            picker = LocalFilePicker(tmp_path, extensions=[".CsV"])

        paths = [row["path"] for row in picker.grid.options["rowData"]]
        assert paths == [str(tmp_path / "DATA.CSV")]

    async def test_show_hidden_files_true_includes_dotfiles(
        self,
        user: User,
        tmp_path: Path,
    ) -> None:
        """Setting `show_hidden_files=True` lists dotfiles too."""
        (tmp_path / ".hidden").write_text("secret")

        await user.open("/ingestion")
        with user:
            picker = LocalFilePicker(tmp_path, show_hidden_files=True)

        paths = [row["path"] for row in picker.grid.options["rowData"]]
        assert paths == [str(tmp_path / ".hidden")]

    async def test_no_parent_entry_when_directory_is_upper_limit(
        self,
        user: User,
        tmp_path: Path,
    ) -> None:
        """No '..' row is shown when the current directory is the upper limit."""
        await user.open("/ingestion")
        with user:
            picker = LocalFilePicker(tmp_path)

        paths = [row["path"] for row in picker.grid.options["rowData"]]
        assert str(tmp_path.parent) not in paths

    async def test_parent_entry_shown_and_navigates_up_below_upper_limit(
        self,
        user: User,
        tmp_path: Path,
    ) -> None:
        """A '..' row is shown, and double-clicking it navigates to the parent."""
        sub_dir = tmp_path / "sub"
        sub_dir.mkdir()

        await user.open("/ingestion")
        with user:
            picker = LocalFilePicker(sub_dir, upper_limit=tmp_path)
            rows = picker.grid.options["rowData"]
            assert rows[0]["path"] == str(tmp_path)

            event = events.GenericEventArguments(
                sender=picker.grid,
                client=picker.grid.client,
                args={"data": {"path": rows[0]["path"]}},
            )
            await picker.handle_double_click(event)

        assert picker.path == tmp_path
