import asyncio
import json
from types import SimpleNamespace

import pytest

from khoj.processor.conversation.utils import ChatEvent
from khoj.routers.helpers import parse_chat_event, read_chat_stream
from khoj.utils.rawconfig import ChatRequestBody


@pytest.mark.parametrize(
    "model_output",
    [
        '{"type": "summary", "items": [1, 2]}',
        '{"type": "status", "data": "hello"}',
        '{"answer": "hi"}',
    ],
)
def test_read_chat_stream_preserves_json_model_responses(model_output):
    async def chunks():
        yield model_output
        yield ChatEvent.END_EVENT.value

    result = asyncio.run(read_chat_stream(chunks()))

    assert result["response"] == model_output


def test_read_chat_stream_still_parses_protocol_events():
    async def chunks():
        yield json.dumps({"type": ChatEvent.REFERENCES.value, "data": {"context": ["a"]}})
        yield ChatEvent.END_EVENT.value
        yield "hello"
        yield ChatEvent.END_EVENT.value

    result = asyncio.run(read_chat_stream(chunks()))

    assert result["references"] == {"context": ["a"]}
    assert result["response"] == "hello"


def test_parse_chat_event_rejects_model_json_and_accepts_protocol_events():
    assert parse_chat_event('{"type": "summary", "data": "hello"}') is None
    assert parse_chat_event('{"type": "message", "data": "hello"}') is None
    assert parse_chat_event('{"answer": "hi"}') is None
    assert parse_chat_event('{"type": "references", "data": {}}') == {"type": "references", "data": {}}
    assert parse_chat_event("not json") is None


@pytest.mark.anyio
async def test_websocket_chat_preserves_json_message(monkeypatch):
    from khoj.routers import api_chat

    sent = []

    class FakeWebSocket:
        headers = {}
        scope = {"user": SimpleNamespace(object=SimpleNamespace(id=1))}

        async def send_text(self, text):
            sent.append(text)

    async def fake_event_generator(body, user_scope, common, headers, request_obj, interrupt_queue=None):
        yield '{"answer": "hi"}'
        yield json.dumps({"type": ChatEvent.END_LLM_RESPONSE.value, "data": ""})
        yield ChatEvent.END_EVENT.value

    monkeypatch.setattr(api_chat, "event_generator", fake_event_generator)

    await api_chat.process_chat_request(FakeWebSocket(), ChatRequestBody(q="hi"), SimpleNamespace(client="web"), None)

    assert '{"answer": "hi"}' in sent
    assert not any('"error"' in text for text in sent)
