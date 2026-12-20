import asyncio
import subprocess

import pytest

from khoj.processor.operator.operator_actions import (
    OperatorAction,
    TextEditorCreateAction,
    TextEditorInsertAction,
    TextEditorStrReplaceAction,
)
from khoj.processor.operator.operator_environment_base import EnvState
from khoj.processor.operator.operator_environment_computer import ComputerEnvironment


class _Env(ComputerEnvironment):
    async def get_state(self) -> EnvState:
        return EnvState(height=768, width=1024, screenshot=None, url="desktop")


def _step(action: OperatorAction):
    return asyncio.run(_Env(provider="local").step(action))


def _str_replace(path, old_str, new_str):
    return _step(TextEditorStrReplaceAction(path=str(path), old_str=old_str, new_str=new_str))


def test_str_replace_matches_old_str_literally(tmp_path):
    target = tmp_path / "notes.txt"
    target.write_text("version v1.0 and v1x0\n")

    result = _str_replace(target, "v1.0", "v2.0")

    assert result.error is None
    assert target.read_text() == "version v2.0 and v1x0\n"


def test_str_replace_bracket_expression(tmp_path):
    target = tmp_path / "code.py"
    target.write_text("a[0] = 1\n")

    result = _str_replace(target, "a[0]", "a[1]")

    assert result.error is None
    assert target.read_text() == "a[1] = 1\n"


def test_str_replace_preserves_tabs_and_spans_lines(tmp_path):
    target = tmp_path / "code.py"
    target.write_text("\tif x:\n\t\tpass\n")

    result = _str_replace(target, "\tif x:\n\t\tpass", "\tif y:\n\t\tpass")

    assert result.error is None
    assert target.read_text() == "\tif y:\n\t\tpass\n"


def test_str_replace_missing_old_str_errors_and_leaves_file_unchanged(tmp_path):
    target = tmp_path / "notes.txt"
    target.write_text("hello\n")

    result = _str_replace(target, "missing", "x")

    assert result.error is not None
    assert "not found" in result.error
    assert target.read_text() == "hello\n"


def test_str_replace_ambiguous_old_str_errors_and_leaves_file_unchanged(tmp_path):
    target = tmp_path / "notes.txt"
    target.write_text("foo foo\n")

    result = _str_replace(target, "foo", "bar")

    assert result.error is not None
    assert "matches 2 places" in result.error
    assert target.read_text() == "foo foo\n"


@pytest.mark.skipif(
    subprocess.run(["sed", "--version"], capture_output=True).returncode != 0,
    reason="text_editor_insert requires GNU sed",
)
def test_tab_indented_file_round_trips_through_create_insert_and_str_replace(tmp_path):
    target = tmp_path / "code.py"

    # Act
    created = _step(TextEditorCreateAction(path=str(target), file_text="def f():\n\tif x:\n\t\tpass"))
    inserted = _step(TextEditorInsertAction(path=str(target), insert_line=1, new_str="\t# check x"))
    replaced = _str_replace(target, "\t# check x\n\tif x:", "\tif y:")

    # Assert
    assert (created.error, inserted.error, replaced.error) == (None, None, None)
    assert target.read_text() == "def f():\n\tif y:\n\t\tpass\n"
