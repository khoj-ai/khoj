import io
import os
import tempfile
import zipfile
from types import SimpleNamespace

import pytest

from khoj.processor.content.docx.docx_to_entries import MAX_DOCX_UNCOMPRESSED_BYTES, DocxToEntries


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


def test_skip_docx_exceeding_uncompressed_size_limit():
    "Skip DOCX file that decompresses beyond size limit."
    # Arrange
    oversized_docx = io.BytesIO()
    with (
        zipfile.ZipFile("tests/data/docx/iceland.docx") as source_zip,
        zipfile.ZipFile(oversized_docx, "w", zipfile.ZIP_DEFLATED) as oversized_zip,
    ):
        for entry in source_zip.infolist():
            oversized_zip.writestr(entry, source_zip.read(entry))
        with oversized_zip.open("word/media/padding.bin", "w", force_zip64=True) as padding:
            for _ in range(MAX_DOCX_UNCOMPRESSED_BYTES // 2**20 + 1):
                padding.write(bytes(2**20))

    # Act
    docx_texts = DocxToEntries.extract_text(oversized_docx.getvalue())

    # Assert
    assert docx_texts == []


@pytest.fixture
def tracked_docx_tempfiles(monkeypatch, tmp_path):
    "Track temp files created to extract DOCX text."
    created = []
    named_temporary_file = tempfile.NamedTemporaryFile

    def create_tempfile(*args, **kwargs):
        handle = named_temporary_file(*args, **{**kwargs, "dir": tmp_path})
        created.append(handle)
        return handle

    monkeypatch.setattr("khoj.processor.content.docx.docx_to_entries.tempfile.NamedTemporaryFile", create_tempfile)
    return created


def test_extract_text_closes_tempfile_before_loading(monkeypatch, tracked_docx_tempfiles):
    "The loader can only reopen the DOCX once the writer handle is closed."
    # Arrange
    with open("tests/data/docx/iceland.docx", "rb") as f:
        docx_bytes = f.read()
    observed = {}

    class FakeLoader:
        def __init__(self, path):
            observed["closed_at_construction"] = tracked_docx_tempfiles[0].closed
            with open(path, "rb") as file:
                observed["content"] = file.read()

        def load(self):
            return [SimpleNamespace(page_content="hello")]

    monkeypatch.setattr("khoj.processor.content.docx.docx_to_entries.Docx2txtLoader", FakeLoader)

    # Act
    docx_texts = DocxToEntries.extract_text(docx_bytes)

    # Assert
    assert docx_texts == ["hello"]
    assert observed == {"closed_at_construction": True, "content": docx_bytes}
    assert len(tracked_docx_tempfiles) == 1
    assert not os.path.exists(tracked_docx_tempfiles[0].name)


def test_extract_text_removes_tempfile_on_loader_error(monkeypatch, tracked_docx_tempfiles):
    "A failing loader must not leave the temporary DOCX behind."
    # Arrange
    with open("tests/data/docx/iceland.docx", "rb") as f:
        docx_bytes = f.read()

    class RaisingLoader:
        def __init__(self, path):
            raise RuntimeError("loader construction failed")

    monkeypatch.setattr("khoj.processor.content.docx.docx_to_entries.Docx2txtLoader", RaisingLoader)

    # Act
    docx_texts = DocxToEntries.extract_text(docx_bytes)

    # Assert
    assert docx_texts == []
    assert len(tracked_docx_tempfiles) == 1
    assert not os.path.exists(tracked_docx_tempfiles[0].name)


@pytest.mark.django_db
def test_docx_file_object_stores_joined_text(search_config, default_user):
    from khoj.database.models import FileObject
    from khoj.search_type import text_search

    with open("tests/data/docx/iceland.docx", "rb") as f:
        docx_bytes = f.read()
    docx_path = "tests/data/docx/iceland.docx"

    file_to_text_map, _ = DocxToEntries.extract_docx_entries({docx_path: docx_bytes})
    text_search.setup(DocxToEntries, {docx_path: docx_bytes}, regenerate=True, user=default_user)

    file_object = FileObject.objects.get(user=default_user, file_name=docx_path)
    assert isinstance(file_object.raw_text, str)
    assert file_object.raw_text == "\n\n".join(file_to_text_map[docx_path])
    assert file_object.raw_text.startswith("The Icelandic horse")
