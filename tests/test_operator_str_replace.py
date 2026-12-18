import asyncio

from khoj.processor.operator.operator_actions import TextEditorStrReplaceAction
from khoj.processor.operator.operator_environment_base import EnvState
from khoj.processor.operator.operator_environment_computer import ComputerEnvironment


class _Env(ComputerEnvironment):
    async def get_state(self) -> EnvState:
        return EnvState(height=768, width=1024, screenshot=None, url="desktop")


def _str_replace(path, old_str, new_str):
    env = _Env(provider="local")
    action = TextEditorStrReplaceAction(path=str(path), old_str=old_str, new_str=new_str)
    return asyncio.run(env.step(action))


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
