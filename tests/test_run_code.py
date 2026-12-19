import base64
from unittest.mock import AsyncMock, MagicMock, patch

import pytest

from khoj.processor.tools.run_code import execute_terrarium


def mock_terrarium_response(payload):
    response = AsyncMock()
    response.status = 200
    response.json = AsyncMock(return_value=payload)

    post_context = MagicMock()
    post_context.__aenter__ = AsyncMock(return_value=response)
    post_context.__aexit__ = AsyncMock(return_value=False)

    session = MagicMock()
    session.post = MagicMock(return_value=post_context)

    session_context = MagicMock()
    session_context.__aenter__ = AsyncMock(return_value=session)
    session_context.__aexit__ = AsyncMock(return_value=False)

    return session_context


@pytest.mark.anyio
async def test_execute_terrarium_decodes_output_files_with_unknown_mimetype():
    "Output files without a known mimetype, like .org, should still be decoded as text."
    # Arrange
    org_content = "#+TITLE: Notes\n\nSome org content"
    output_files = [
        {"filename": "/home/user/notes.org", "b64_data": base64.b64encode(org_content.encode()).decode()},
        {"filename": "/home/user/results.dat", "b64_data": base64.b64encode(b"\x00\x01").decode()},
    ]
    session_context = mock_terrarium_response({"output_files": output_files})

    # Act
    with patch("aiohttp.ClientSession", return_value=session_context):
        result = await execute_terrarium("print('hello')", [], "http://sandbox")

    # Assert
    assert result["output_files"][0]["b64_data"] == org_content
    # Unknown binary types are left base64 encoded instead of raising
    assert result["output_files"][1]["b64_data"] == output_files[1]["b64_data"]
