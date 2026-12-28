import json
from unittest.mock import patch

import httpx
import openai
import pytest
from google import genai
from google.genai import types as gtypes
from langchain_core.messages.chat import ChatMessage

from khoj.processor.conversation.google import utils as gemini_utils
from khoj.processor.conversation.openai import utils as openai_utils
from khoj.utils import constants


class TestPromptCacheCost:
    """Cached prompt tokens are billed once, at the cache read rate, whichever API reports them."""

    # 10,000 prompt tokens of which 8,000 were read from the prompt cache, and 200 output tokens.
    # OpenAI and Gemini count the cached tokens inside the prompt total.
    chat_usage = {
        "prompt_tokens": 10000,
        "completion_tokens": 200,
        "total_tokens": 10200,
        "prompt_tokens_details": {"cached_tokens": 8000},
    }
    responses_usage = {
        "input_tokens": 10000,
        "input_tokens_details": {"cached_tokens": 8000},
        "output_tokens": 200,
        "output_tokens_details": {"reasoning_tokens": 0},
        "total_tokens": 10200,
    }
    gemini_usage = {"promptTokenCount": 10000, "cachedContentTokenCount": 8000, "candidatesTokenCount": 200}

    @staticmethod
    def expected_cost(model):
        price = constants.model_to_cost[model]
        return (2000 * price["input"] + 8000 * price["cache_read"] + 200 * price["output"]) / 1e6

    @staticmethod
    def sse(events, done=True):
        body = "".join(f"data: {json.dumps(event)}\n\n" for event in events)
        if done:
            body += "data: [DONE]\n\n"
        return httpx.Response(200, headers={"content-type": "text/event-stream"}, content=body.encode())

    def chat_stream(self, request):
        base = {"id": "chatcmpl-1", "object": "chat.completion.chunk", "created": 0, "model": "m"}
        return self.sse(
            [
                {**base, "choices": [{"index": 0, "delta": {"role": "assistant", "content": "Hi"}}]},
                {**base, "choices": [{"index": 0, "delta": {}, "finish_reason": "stop"}]},
                {**base, "choices": [], "usage": self.chat_usage},
            ]
        )

    def responses_stream(self, request):
        message = {
            "type": "message",
            "id": "msg_1",
            "status": "completed",
            "role": "assistant",
            "content": [{"type": "output_text", "text": "Hi", "annotations": []}],
        }
        response = {
            "id": "resp_1",
            "object": "response",
            "created_at": 0,
            "model": "m",
            "status": "completed",
            "output": [message],
            "parallel_tool_calls": True,
            "tool_choice": "auto",
            "tools": [],
            "usage": self.responses_usage,
        }
        created = {**response, "status": "in_progress", "output": [], "usage": None}
        return self.sse(
            [
                {"type": "response.created", "sequence_number": 0, "response": created},
                {
                    "type": "response.output_item.added",
                    "sequence_number": 1,
                    "output_index": 0,
                    "item": {**message, "status": "in_progress", "content": []},
                },
                {
                    "type": "response.content_part.added",
                    "sequence_number": 2,
                    "item_id": "msg_1",
                    "output_index": 0,
                    "content_index": 0,
                    "part": {"type": "output_text", "text": "", "annotations": []},
                },
                {
                    "type": "response.output_text.delta",
                    "sequence_number": 3,
                    "item_id": "msg_1",
                    "output_index": 0,
                    "content_index": 0,
                    "delta": "Hi",
                    "logprobs": [],
                },
                {"type": "response.completed", "sequence_number": 4, "response": response},
            ]
        )

    def gemini_response(self, request):
        body = {
            "candidates": [{"content": {"role": "model", "parts": [{"text": "Hi"}]}, "finishReason": "STOP"}],
            "usageMetadata": self.gemini_usage,
        }
        if ":streamGenerateContent" in request.url.path:
            return self.sse([body], done=False)
        return httpx.Response(200, json=body)

    def test_openai_compatible_chat_completion_bills_cached_tokens_once(self):
        model, base_url = "gpt-5-mini-2025-08-07", "https://openai-proxy.example.com/v1"
        tracer = {}
        client = openai.OpenAI(
            api_key="key", base_url=base_url, http_client=httpx.Client(transport=httpx.MockTransport(self.chat_stream))
        )
        with patch.dict(openai_utils.openai_clients, {f"key--{base_url}": client}):
            openai_utils.completion_with_backoff(
                [ChatMessage(role="user", content="Hi")], model, "key", base_url, tracer=tracer
            )

        assert tracer["usage"]["input_tokens"] == 2000
        assert tracer["usage"]["cache_read_tokens"] == 8000
        assert tracer["usage"]["cost"] == pytest.approx(self.expected_cost(model))

    @pytest.mark.asyncio
    async def test_openai_compatible_async_chat_completion_bills_cached_tokens_once(self):
        model, base_url = "gpt-5-mini-2025-08-07", "https://openai-proxy.example.com/v1"
        tracer = {}
        client = openai.AsyncOpenAI(
            api_key="key",
            base_url=base_url,
            http_client=httpx.AsyncClient(transport=httpx.MockTransport(self.chat_stream)),
        )
        with patch.dict(openai_utils.openai_async_clients, {f"key--{base_url}": client}):
            async for _ in openai_utils.chat_completion_with_backoff(
                [ChatMessage(role="user", content="Hi")], model, "key", base_url, tracer=tracer
            ):
                pass

        assert tracer["usage"]["input_tokens"] == 2000
        assert tracer["usage"]["cache_read_tokens"] == 8000
        assert tracer["usage"]["cost"] == pytest.approx(self.expected_cost(model))

    @pytest.mark.asyncio
    async def test_openai_async_responses_bills_cached_tokens_once(self):
        model, base_url = "gpt-5-mini-2025-08-07", None
        tracer = {}
        client = openai.AsyncOpenAI(
            api_key="key", http_client=httpx.AsyncClient(transport=httpx.MockTransport(self.responses_stream))
        )
        with patch.dict(openai_utils.openai_async_clients, {f"key--{base_url}": client}):
            async for _ in openai_utils.responses_chat_completion_with_backoff(
                [ChatMessage(role="user", content="Hi")], model, "key", base_url, tracer=tracer
            ):
                pass

        assert tracer["usage"]["input_tokens"] == 2000
        assert tracer["usage"]["cache_read_tokens"] == 8000
        assert tracer["usage"]["cost"] == pytest.approx(self.expected_cost(model))

    @pytest.mark.parametrize("model", ["gemini-4-helium", "gemini-2.5-flash"])
    def test_gemini_bills_cached_tokens_once(self, model):
        tracer = {}
        client = genai.Client(
            api_key="key",
            http_options=gtypes.HttpOptions(
                httpx_client=httpx.Client(transport=httpx.MockTransport(self.gemini_response))
            ),
        )
        with patch.dict(gemini_utils.gemini_clients, {"key": client}):
            gemini_utils.gemini_completion_with_backoff(
                [ChatMessage(role="user", content="Hi")], "", model, api_key="key", tracer=tracer
            )

        assert tracer["usage"]["input_tokens"] == 2000
        assert tracer["usage"]["cache_read_tokens"] == 8000
        assert tracer["usage"]["cost"] == pytest.approx(self.expected_cost(model))

    @pytest.mark.asyncio
    @pytest.mark.parametrize("model", ["gemini-4-helium", "gemini-2.5-flash"])
    async def test_gemini_async_bills_cached_tokens_once(self, model):
        tracer = {}
        client = genai.Client(
            api_key="key",
            http_options=gtypes.HttpOptions(async_client_args={"transport": httpx.MockTransport(self.gemini_response)}),
        )
        with patch.dict(gemini_utils.gemini_clients, {"key": client}):
            async for _ in gemini_utils.gemini_chat_completion_with_backoff(
                [ChatMessage(role="user", content="Hi")], model, api_key="key", api_base_url=None, tracer=tracer
            ):
                pass

        assert tracer["usage"]["input_tokens"] == 2000
        assert tracer["usage"]["cache_read_tokens"] == 8000
        assert tracer["usage"]["cost"] == pytest.approx(self.expected_cost(model))
