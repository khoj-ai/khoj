import threading
from types import SimpleNamespace
from unittest.mock import Mock

import pytest

from khoj.database.adapters import ConversationAdapters
from khoj.routers import helpers


@pytest.mark.anyio
async def test_send_message_to_model_wrapper_keeps_event_loop_free(monkeypatch):
    "Ensure the synchronous model call runs in a worker thread instead of blocking the event loop."
    # Arrange
    chat_model = SimpleNamespace(id=1, name="test-model", vision_enabled=False, tokenizer=None)

    async def get_default_chat_model(*args, **kwargs):
        return chat_model

    async def get_chat_model_slot(*args, **kwargs):
        return None

    async def get_chat_models_with_fallbacks(*args, **kwargs):
        return []

    async def get_max_context_size(*args, **kwargs):
        return 1024

    monkeypatch.setattr(ConversationAdapters, "aget_default_chat_model", get_default_chat_model)
    monkeypatch.setattr(ConversationAdapters, "aget_chat_model_slot", get_chat_model_slot)
    monkeypatch.setattr(ConversationAdapters, "aget_chat_models_with_fallbacks", get_chat_models_with_fallbacks)
    monkeypatch.setattr(ConversationAdapters, "aget_max_context_size", get_max_context_size)
    monkeypatch.setattr(helpers, "generate_chatml_messages_with_context", Mock(return_value=[]))

    event_loop_thread = threading.get_ident()
    model_call_thread = {}

    def send_message_to_model(**kwargs):
        model_call_thread["ident"] = threading.get_ident()
        return "model response"

    monkeypatch.setattr(helpers, "send_message_to_model", send_message_to_model)

    # Act
    response = await helpers.send_message_to_model_wrapper(query="test query")

    # Assert
    assert response == "model response"
    assert model_call_thread["ident"] != event_loop_thread, "Model call ran on the event loop thread"
