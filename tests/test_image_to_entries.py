from khoj.processor.content.images.image_to_entries import ImageToEntries


def test_png_to_jsonl():
    with open("tests/data/images/testocr.png", "rb") as f:
        image_bytes = f.read()
    data = {"tests/data/images/testocr.png": image_bytes}
    entries = ImageToEntries.extract_image_entries(image_files=data)
    assert len(entries) == 2
    assert "opencv-python" in entries[1][0].raw


def test_jpg_to_jsonl():
    with open("tests/data/images/nasdaq.jpg", "rb") as f:
        image_bytes = f.read()
    data = {"tests/data/images/nasdaq.jpg": image_bytes}
    entries = ImageToEntries.extract_image_entries(image_files=data)
    assert len(entries) == 2
    assert "investments" in entries[1][0].raw


def test_identical_image_text_keeps_its_own_attribution():
    entries = ImageToEntries.convert_image_entries_to_maps(
        ["same extracted text", "same extracted text"],
        [("same extracted text", "a.png"), ("same extracted text", "b.png")],
    )

    assert [entry.file for entry in entries] == ["a.png", "b.png"]
