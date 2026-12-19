from types import SimpleNamespace
from unittest.mock import patch

import pytest
import requests

from khoj.processor.image.generate import generate_image_with_imagineart
from khoj.routers.helpers import ImageShape


class FakeResponse:
    def __init__(self, payload=None, content=b"", status_code=200):
        self._payload = payload or {}
        self.content = content
        self.status_code = status_code

    def json(self):
        return self._payload

    def raise_for_status(self):
        if self.status_code >= 400:
            raise requests.HTTPError(f"{self.status_code} error", response=self)


def test_generate_image_with_imagineart_polls_until_completed():
    config = SimpleNamespace(api_key="test-key")
    submit = FakeResponse({"data": {"id": "gen-123", "status": "queued"}}, status_code=202)
    running = FakeResponse({"data": {"id": "gen-123", "status": "running"}})
    completed = FakeResponse(
        {"data": {"id": "gen-123", "status": "completed", "images": [{"url": "https://example.com/cat.png"}]}}
    )
    download = FakeResponse(content=b"png-bytes")

    with (
        patch("khoj.processor.image.generate.requests.post", return_value=submit) as mock_post,
        patch(
            "khoj.processor.image.generate.requests.get",
            side_effect=[running, completed, download],
        ) as mock_get,
        patch("khoj.processor.image.generate.convert_image_to_webp", return_value=b"webp-bytes"),
        patch("khoj.processor.image.generate.time.sleep"),
    ):
        result = generate_image_with_imagineart("a cat", config, "imagineart-2.0", ImageShape.PORTRAIT)

    assert result == b"webp-bytes"
    mock_post.assert_called_once_with(
        "https://api.imagine.art/v1/image/generate",
        headers={"Authorization": "Bearer test-key", "Content-Type": "application/json"},
        json={"model": "imagineart-2.0", "input": {"prompt": "a cat", "aspect_ratio": "3:4"}},
        timeout=30,
    )
    assert mock_get.call_args_list[0].args[0] == "https://api.imagine.art/v1/generations/gen-123/status"
    assert mock_get.call_args_list[-1].args[0] == "https://example.com/cat.png"


def test_generate_image_with_imagineart_raises_on_failed_generation():
    config = SimpleNamespace(api_key="test-key")
    submit = FakeResponse({"data": {"id": "gen-123", "status": "queued"}}, status_code=202)
    failed = FakeResponse({"data": {"id": "gen-123", "status": "failed", "error": "blocked"}})

    with (
        patch("khoj.processor.image.generate.requests.post", return_value=submit),
        patch("khoj.processor.image.generate.requests.get", return_value=failed),
        patch("khoj.processor.image.generate.time.sleep"),
        pytest.raises(requests.RequestException, match="failed"),
    ):
        generate_image_with_imagineart("a cat", config, "imagineart-2.0")


def test_generate_image_with_imagineart_requires_api_key():
    config = SimpleNamespace(api_key=None)

    with pytest.raises(ValueError, match="API key"):
        generate_image_with_imagineart("a cat", config, "imagineart-2.0")
