import os
import tempfile
from types import SimpleNamespace

from khoj.processor.content.docx.docx_to_entries import DocxToEntries


def test_single_page_docx_to_jsonl():
    "Convert single page DOCX file to jsonl."
    # Act
    # Extract Entries from specified Docx files
    # Read singlepage.docx into memory as bytes
    with open("tests/data/docx/iceland.docx", "rb") as f:
        docx_bytes = f.read()

    data = {"tests/data/docx/iceland.docx": docx_bytes}
    entries = DocxToEntries.extract_docx_entries(docx_files=data)

    # Assert
    assert "The Icelandic horse" in entries[0]["tests/data/docx/iceland.docx"][0]
    assert len(entries) == 2
    assert len(entries[1]) == 1


def test_multi_page_docx_to_jsonl():
    "Convert multi page DOCX file to jsonl."
    # Act
    # Extract Entries from specified Docx files
    # Read multipage.docx into memory as bytes
    with open("tests/data/docx/bangalore.docx", "rb") as f:
        docx_bytes = f.read()

    data = {"tests/data/docx/bangalore.docx": docx_bytes}
    entries = DocxToEntries.extract_docx_entries(docx_files=data)

    # Assert
    assert "Bangalore" in entries[0]["tests/data/docx/bangalore.docx"][0]
    assert len(entries) == 2
    assert len(entries[1]) == 1


def test_extract_text_closes_tempfile_before_loading(monkeypatch, tmp_path):
    "The loader can only reopen the DOCX once the writer handle is closed."
    created_tempfiles = []
    named_temporary_file = tempfile.NamedTemporaryFile

    def create_tempfile(*args, **kwargs):
        kwargs["dir"] = tmp_path
        handle = named_temporary_file(*args, **kwargs)
        created_tempfiles.append(handle)
        return handle

    monkeypatch.setattr("khoj.processor.content.docx.docx_to_entries.tempfile.NamedTemporaryFile", create_tempfile)

    observed = {}

    class FakeLoader:
        def __init__(self, path):
            observed["closed_at_construction"] = created_tempfiles[0].closed
            with open(path, "rb") as file:
                observed["content"] = file.read()

        def load(self):
            return [SimpleNamespace(page_content="hello")]

    monkeypatch.setattr("khoj.processor.content.docx.docx_to_entries.Docx2txtLoader", FakeLoader)

    assert DocxToEntries.extract_text(b"fake docx bytes") == ["hello"]
    assert observed == {"closed_at_construction": True, "content": b"fake docx bytes"}
    assert len(created_tempfiles) == 1
    assert created_tempfiles[0].closed
    assert not os.path.exists(created_tempfiles[0].name)


def test_extract_text_removes_tempfile_on_loader_error(monkeypatch, tmp_path):
    "A failing loader must not leave the temporary DOCX behind."
    created_tempfiles = []
    named_temporary_file = tempfile.NamedTemporaryFile

    def create_tempfile(*args, **kwargs):
        kwargs["dir"] = tmp_path
        handle = named_temporary_file(*args, **kwargs)
        created_tempfiles.append(handle)
        return handle

    monkeypatch.setattr("khoj.processor.content.docx.docx_to_entries.tempfile.NamedTemporaryFile", create_tempfile)

    class RaisingLoader:
        def __init__(self, path):
            raise RuntimeError("loader construction failed")

    monkeypatch.setattr("khoj.processor.content.docx.docx_to_entries.Docx2txtLoader", RaisingLoader)

    assert DocxToEntries.extract_text(b"fake docx bytes") == []
    assert len(created_tempfiles) == 1
    assert created_tempfiles[0].closed
    assert not os.path.exists(created_tempfiles[0].name)
