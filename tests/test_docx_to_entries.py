import io
import zipfile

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
