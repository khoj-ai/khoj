"""
Test request parameters sent to and responses parsed from OpenAI, Anthropic and Gemini models.

Real provider SDK clients are used. Only their HTTP transport is faked.
"""

import base64
import json
import re

import anthropic
import httpx2
import openai
import pytest
from google import genai
from google.genai import types as gtypes
from langchain_core.messages.chat import ChatMessage
from pydantic import BaseModel

from khoj.database.models import ChatModel
from khoj.processor.conversation.anthropic import utils as anthropic_utils
from khoj.processor.conversation.anthropic.anthropic_chat import (
    anthropic_send_message_to_model,
    converse_anthropic,
)
from khoj.processor.conversation.google import utils as gemini_utils
from khoj.processor.conversation.google.gemini_chat import (
    converse_gemini,
    gemini_send_message_to_model,
)
from khoj.processor.conversation.openai import utils as openai_utils
from khoj.processor.conversation.openai.gpt import (
    converse_openai,
    openai_send_message_to_model,
)
from khoj.processor.conversation.utils import (
    ResearchIteration,
    ResponseWithThought,
    construct_iteration_history,
    generate_chatml_messages_with_context,
)
from khoj.routers.helpers import send_message_to_model
from khoj.utils.helpers import ToolDefinition
from tests.helpers import AiModelApiFactory, ChatModelFactory

API_KEY = "test-api-key"
OPENAI_COMPATIBLE_API = "https://api.example.com/v1"
SAMPLING_PARAMS = {"temperature", "top_p", "top_k", "stop", "stop_sequences", "topP", "topK", "stopSequences"}
EFFORTS = [effort.value for effort in ChatModel.ReasoningEffort]

MESSAGES = [
    ChatMessage(role="system", content="Be terse."),
    ChatMessage(role="user", content="What is 17*23?"),
]


class Answer(BaseModel):
    answer: int


class FakeModelApi:
    """Record requests to model API and reply with queued responses."""

    def __init__(self):
        self.requests: list[httpx2.Request] = []
        self.responses: list[httpx2.Response] = []
        self.transport = httpx2.MockTransport(self.handle)

    def handle(self, request: httpx2.Request) -> httpx2.Response:
        self.requests.append(request)
        return self.responses.pop(0)

    def reply_json(self, body: dict):
        self.responses.append(httpx2.Response(200, json=body))

    def reply_sse(self, events: list[dict], named=False, done=False):
        "Reply with server sent events. Name events by their type if named. End with [DONE] if done."
        lines = [(f"event: {e['type']}\n" if named else "") + f"data: {json.dumps(e)}\n\n" for e in events]
        content = "".join(lines) + ("data: [DONE]\n\n" if done else "")
        self.responses.append(httpx2.Response(200, headers={"content-type": "text/event-stream"}, content=content))

    @property
    def body(self) -> dict:
        return json.loads(self.requests[-1].content)


@pytest.fixture
def model_api(monkeypatch) -> FakeModelApi:
    "Route model API calls by all provider SDK clients to a fake model API"
    api = FakeModelApi()
    sync_http, async_http = httpx2.Client(transport=api.transport), httpx2.AsyncClient(transport=api.transport)
    for base_url in [None, OPENAI_COMPATIBLE_API]:
        client_key = f"{API_KEY}--{base_url}"
        sync_client = openai.OpenAI(api_key=API_KEY, base_url=base_url, http_client=sync_http)
        async_client = openai.AsyncOpenAI(api_key=API_KEY, base_url=base_url, http_client=async_http)
        monkeypatch.setitem(openai_utils.openai_clients, client_key, sync_client)
        monkeypatch.setitem(openai_utils.openai_async_clients, client_key, async_client)
    monkeypatch.setitem(
        anthropic_utils.anthropic_clients, API_KEY, anthropic.Anthropic(api_key=API_KEY, http_client=sync_http)
    )
    monkeypatch.setitem(
        anthropic_utils.anthropic_async_clients,
        API_KEY,
        anthropic.AsyncAnthropic(api_key=API_KEY, http_client=async_http),
    )
    http_options = gtypes.HttpOptions(httpx_client=sync_http, httpx_async_client=async_http)
    monkeypatch.setitem(gemini_utils.gemini_clients, API_KEY, genai.Client(api_key=API_KEY, http_options=http_options))
    return api


async def collect(response_stream) -> tuple[str, str]:
    "Aggregate text and thoughts from streamed model response"
    text, thought = "", ""
    async for chunk in response_stream:
        text += chunk.text or ""
        thought += chunk.thought or ""
    return text, thought


# OpenAI Responses API
# ----------------------------------------------------------------------------------------------------------------
def openai_response(output: list[dict]) -> dict:
    return {
        "id": "resp_1",
        "object": "response",
        "created_at": 0,
        "model": "gpt-test",
        "status": "completed",
        "output": output,
        "parallel_tool_calls": True,
        "tool_choice": "auto",
        "tools": [],
        "usage": {
            "input_tokens": 10,
            "output_tokens": 5,
            "total_tokens": 15,
            "input_tokens_details": {"cached_tokens": 0},
            "output_tokens_details": {"reasoning_tokens": 2},
        },
    }


REASONING_ITEM = {
    "type": "reasoning",
    "id": "rs_1",
    "summary": [{"type": "summary_text", "text": "Multiply 17 by 23."}],
    "encrypted_content": "encrypted",
}


def message_item(text: str) -> dict:
    return {
        "type": "message",
        "id": "msg_1",
        "role": "assistant",
        "status": "completed",
        "content": [{"type": "output_text", "text": text, "annotations": []}],
    }


@pytest.mark.parametrize("effort", [None, *EFFORTS])
def test_openai_responses_api_enables_reasoning_summary_with_configured_effort(model_api, effort):
    # Arrange
    model_api.reply_json(openai_response([REASONING_ITEM, message_item("391")]))

    # Act
    response = openai_send_message_to_model(MESSAGES, API_KEY, "gpt-test", effort=effort)

    # Assert
    body = model_api.body
    expected_reasoning = {"summary": "auto"} | ({"effort": effort} if effort else {})
    assert body["reasoning"] == expected_reasoning
    assert body["include"] == ["reasoning.encrypted_content"]
    assert body["store"] is False
    assert not SAMPLING_PARAMS & body.keys()
    assert response.text == "391"
    assert response.thought == "Multiply 17 by 23."


def test_openai_responses_api_requests_reasoning_with_structured_output(model_api):
    # Arrange
    model_api.reply_json(openai_response([REASONING_ITEM, message_item('{"answer": 391}')]))

    # Act
    response = openai_send_message_to_model(
        MESSAGES, API_KEY, "gpt-test", response_type="json_object", response_schema=Answer
    )

    # Assert
    body = model_api.body
    assert body["text"]["format"]["type"] == "json_schema"
    assert body["text"]["format"]["name"] == "Answer"
    assert body["reasoning"] == {"summary": "auto"}
    assert json.loads(response.text) == {"answer": 391}


@pytest.mark.asyncio
async def test_openai_responses_api_streams_reasoning_summary_as_thoughts(model_api):
    # Arrange
    reasoning = {"type": "reasoning", "id": "rs_1", "summary": []}
    message = message_item("") | {"status": "in_progress", "content": []}
    completed = openai_response([REASONING_ITEM, message_item("391")])
    model_api.reply_sse(
        [
            {"type": "response.created", "sequence_number": 0, "response": completed | {"output": []}},
            {"type": "response.output_item.added", "sequence_number": 1, "output_index": 0, "item": reasoning},
            {
                "type": "response.reasoning_summary_part.added",
                "sequence_number": 2,
                "item_id": "rs_1",
                "output_index": 0,
                "summary_index": 0,
                "part": {"type": "summary_text", "text": ""},
            },
            {
                "type": "response.reasoning_summary_text.delta",
                "sequence_number": 3,
                "item_id": "rs_1",
                "output_index": 0,
                "summary_index": 0,
                "delta": "Multiply 17 by 23.",
            },
            {
                "type": "response.reasoning_summary_part.done",
                "sequence_number": 4,
                "item_id": "rs_1",
                "output_index": 0,
                "summary_index": 0,
                "part": {"type": "summary_text", "text": "Multiply 17 by 23."},
            },
            {"type": "response.output_item.done", "sequence_number": 5, "output_index": 0, "item": REASONING_ITEM},
            {"type": "response.output_item.added", "sequence_number": 6, "output_index": 1, "item": message},
            {
                "type": "response.content_part.added",
                "sequence_number": 7,
                "item_id": "msg_1",
                "output_index": 1,
                "content_index": 0,
                "part": {"type": "output_text", "text": "", "annotations": []},
            },
            {
                "type": "response.output_text.delta",
                "sequence_number": 8,
                "item_id": "msg_1",
                "output_index": 1,
                "content_index": 0,
                "delta": "391",
                "logprobs": [],
            },
            {"type": "response.completed", "sequence_number": 9, "response": completed},
        ],
        named=True,
    )

    # Act
    text, thought = await collect(converse_openai(MESSAGES, "gpt-test", API_KEY, effort="low"))

    # Assert
    body = model_api.body
    assert body["reasoning"] == {"summary": "auto", "effort": "low"}
    assert body["include"] == ["reasoning.encrypted_content"]
    assert not SAMPLING_PARAMS & body.keys()
    assert text == "391"
    assert thought.strip() == "Multiply 17 by 23."


# OpenAI Chat Completions API
# ----------------------------------------------------------------------------------------------------------------
def chat_chunk(delta: dict | None = None, finish_reason=None, usage: dict | None = None) -> dict:
    choices = [] if delta is None else [{"index": 0, "delta": delta, "finish_reason": finish_reason}]
    chunk = {"id": "c1", "object": "chat.completion.chunk", "created": 0, "model": "test-model", "choices": choices}
    return chunk | ({"usage": usage} if usage else {})


CHAT_USAGE = {"prompt_tokens": 10, "completion_tokens": 5, "total_tokens": 15}


@pytest.mark.parametrize("effort", [None, *EFFORTS])
def test_openai_compatible_api_only_sets_reasoning_effort_when_configured(model_api, effort):
    # Arrange
    model_api.reply_sse(
        [
            chat_chunk({"role": "assistant", "content": "391"}),
            chat_chunk({}, finish_reason="stop"),
            chat_chunk(usage=CHAT_USAGE),
        ],
        done=True,
    )

    # Act
    response = openai_send_message_to_model(
        MESSAGES, API_KEY, "any-model", effort=effort, api_base_url=OPENAI_COMPATIBLE_API
    )

    # Assert
    body = model_api.body
    assert body.get("reasoning_effort") == effort
    assert "reasoning" not in body and "include" not in body
    assert not SAMPLING_PARAMS & body.keys()
    assert response.text == "391"


def test_openai_compatible_api_requests_structured_output(model_api):
    # Arrange
    model_api.reply_sse(
        [
            chat_chunk({"role": "assistant", "content": '{"answer": 391}'}),
            chat_chunk({}, finish_reason="stop"),
        ],
        done=True,
    )

    # Act
    response = openai_send_message_to_model(
        MESSAGES,
        API_KEY,
        "any-model",
        response_type="json_object",
        response_schema=Answer,
        api_base_url=OPENAI_COMPATIBLE_API,
    )

    # Assert
    body = model_api.body
    assert body["response_format"]["type"] == "json_schema"
    assert body["response_format"]["json_schema"]["name"] == "Answer"
    assert "reasoning_effort" not in body
    assert json.loads(response.text) == {"answer": 391}


@pytest.mark.parametrize(
    "deltas, expected_text, expected_thought",
    [
        # Thoughts in <think> tags split across chunks
        (
            [{"content": "<th"}, {"content": "ink>Multiply"}, {"content": " 17 by 23</th"}, {"content": "ink>391"}],
            "391",
            "Multiply 17 by 23",
        ),  # fmt: skip
        # Thoughts in reasoning_content field
        ([{"reasoning_content": "Multiply 17 by 23"}, {"content": "391"}], "391", "Multiply 17 by 23"),
        # Thoughts in reasoning field
        ([{"reasoning": "Multiply 17 by 23"}, {"content": "391"}], "391", "Multiply 17 by 23"),
        # No thoughts
        ([{"content": "391"}], "391", ""),
    ],
)
def test_openai_compatible_api_parses_thoughts_from_any_model(model_api, deltas, expected_text, expected_thought):
    # Arrange
    model_api.reply_sse(
        [chat_chunk(delta) for delta in deltas] + [chat_chunk({}, finish_reason="stop"), chat_chunk(usage=CHAT_USAGE)],
        done=True,
    )

    # Act
    response = openai_send_message_to_model(MESSAGES, API_KEY, "any-model", api_base_url=OPENAI_COMPATIBLE_API)

    # Assert
    assert response.text == expected_text
    assert response.thought == expected_thought


@pytest.mark.asyncio
@pytest.mark.parametrize(
    "deltas, expected_text, expected_thought",
    [
        # Thoughts in <think> tags split across chunks
        (
            [{"content": "<th"}, {"content": "ink>Multiply"}, {"content": " 17 by 23</th"}, {"content": "ink>391"}],
            "391",
            "Multiply 17 by 23",
        ),  # fmt: skip
        # Thoughts in reasoning_content field before response
        ([{"reasoning_content": "Multiply 17 by 23"}, {"content": "391"}], "391", "Multiply 17 by 23"),
        # Thoughts in reasoning field before response
        ([{"reasoning": "Multiply 17 by 23"}, {"content": "391"}], "391", "Multiply 17 by 23"),
    ],
)
async def test_openai_compatible_api_streams_thoughts_from_any_model(
    model_api, deltas, expected_text, expected_thought
):
    # Arrange
    model_api.reply_sse(
        [chat_chunk(delta) for delta in deltas] + [chat_chunk({}, finish_reason="stop"), chat_chunk(usage=CHAT_USAGE)],
        done=True,
    )
    tracer: dict = {}

    # Act
    text, thought = await collect(
        converse_openai(MESSAGES, "any-model", API_KEY, api_base_url=OPENAI_COMPATIBLE_API, tracer=tracer)
    )

    # Assert
    body = model_api.body
    assert not SAMPLING_PARAMS & body.keys()
    assert "reasoning_effort" not in body
    assert text == expected_text
    assert thought == expected_thought
    assert tracer["usage"]["input_tokens"] == 10


@pytest.mark.asyncio
async def test_openai_compatible_api_stream_ending_mid_thought(model_api):
    "Stream ending with a partial thought end tag, e.g. at output token limit, should yield thoughts and usage."
    # Arrange
    model_api.reply_sse(
        [
            chat_chunk({"role": "assistant", "content": "<think>Multiply 17 by 23</th"}, finish_reason="length"),
            chat_chunk(usage=CHAT_USAGE),
        ],
        done=True,
    )
    client = openai_utils.openai_async_clients[f"{API_KEY}--{OPENAI_COMPATIBLE_API}"]
    response_stream = await client.chat.completions.create(messages=[], model="any-model", stream=True)

    # Act
    thought, usage = "", None
    async for chunk in openai_utils.ain_stream_thought_processor(response_stream):
        thought += chunk.choices[0].delta.thought or "" if chunk.choices else ""
        usage = usage or chunk.usage

    # Assert
    assert thought.startswith("Multiply 17 by 23")
    assert usage.prompt_tokens == 10


# Anthropic Messages API
# ----------------------------------------------------------------------------------------------------------------
def anthropic_events(blocks: list[dict]) -> list[dict]:
    "Build Anthropic message stream events from content blocks with their streamed delta"
    usage = {"input_tokens": 10, "output_tokens": 1, "cache_read_input_tokens": 0, "cache_creation_input_tokens": 0}
    message = {
        "id": "msg_1",
        "type": "message",
        "role": "assistant",
        "model": "claude-test",
        "content": [],
        "stop_reason": None,
        "stop_sequence": None,
        "usage": usage,
    }
    events: list[dict] = [{"type": "message_start", "message": message}]
    for index, (block, deltas) in enumerate(blocks):
        events.append({"type": "content_block_start", "index": index, "content_block": block})
        events += [{"type": "content_block_delta", "index": index, "delta": delta} for delta in deltas]
        events.append({"type": "content_block_stop", "index": index})
    stop_reason = "tool_use" if any(block["type"] == "tool_use" for block, _ in blocks) else "end_turn"
    events.append({"type": "message_delta", "delta": {"stop_reason": stop_reason}, "usage": {"output_tokens": 20}})
    events.append({"type": "message_stop"})
    return events


THINKING_BLOCK = (
    {"type": "thinking", "thinking": "", "signature": ""},
    [{"type": "thinking_delta", "thinking": "Multiply 17 by 23."}, {"type": "signature_delta", "signature": "sig"}],
)


def text_block(text: str):
    return ({"type": "text", "text": ""}, [{"type": "text_delta", "text": text}])


@pytest.mark.parametrize(
    "effort, expected_effort",
    [
        (None, None),
        ("none", "low"),
        ("low", "low"),
        ("medium", "medium"),
        ("high", "high"),
        ("xhigh", "xhigh"),
        ("max", "max"),
    ],  # fmt: skip
)
def test_anthropic_enables_adaptive_thinking_with_configured_effort(model_api, effort, expected_effort):
    # Arrange
    model_api.reply_sse(anthropic_events([THINKING_BLOCK, text_block("391")]), named=True)

    # Act
    response = anthropic_send_message_to_model(MESSAGES, API_KEY, None, "claude-test", effort=effort)

    # Assert
    body = model_api.body
    assert body["thinking"] == {"type": "adaptive", "display": "summarized"}
    assert body.get("output_config", {}).get("effort") == expected_effort
    assert not SAMPLING_PARAMS & body.keys()
    assert response.text == "391"
    assert response.thought == "Multiply 17 by 23."


def test_anthropic_does_not_prefill_json_response(model_api):
    "Assistant response prefill is incompatible with thinking"
    # Arrange
    model_api.reply_sse(anthropic_events([THINKING_BLOCK, text_block('{"answer": 391}')]), named=True)

    # Act
    response = anthropic_send_message_to_model(MESSAGES, API_KEY, None, "claude-test", response_type="json_object")

    # Assert
    body = model_api.body
    assert body["messages"][-1]["role"] == "user"
    assert body["thinking"]["type"] == "adaptive"
    assert json.loads(response.text) == {"answer": 391}


def test_anthropic_gets_structured_output_with_thinking(model_api):
    # Arrange
    model_api.reply_sse(anthropic_events([THINKING_BLOCK, text_block('{"answer": 391}')]), named=True)

    # Act
    response = anthropic_send_message_to_model(
        MESSAGES, API_KEY, None, "claude-test", response_type="json_object", response_schema=Answer, effort="high"
    )

    # Assert
    body = model_api.body
    assert body["output_config"]["effort"] == "high"
    assert body["output_config"]["format"]["type"] == "json_schema"
    assert body["output_config"]["format"]["schema"]["required"] == ["answer"]
    assert "tools" not in body
    assert body["thinking"]["type"] == "adaptive"
    assert json.loads(response.text) == {"answer": 391}


@pytest.mark.asyncio
async def test_anthropic_streams_thoughts_with_configured_effort(model_api):
    # Arrange
    model_api.reply_sse(anthropic_events([THINKING_BLOCK, text_block("391")]), named=True)

    # Act
    text, thought = await collect(converse_anthropic(MESSAGES, "claude-test", API_KEY, effort="high"))

    # Assert
    body = model_api.body
    assert body["thinking"] == {"type": "adaptive", "display": "summarized"}
    assert body["output_config"] == {"effort": "high"}
    assert not SAMPLING_PARAMS & body.keys()
    assert text == "391"
    assert thought == "Multiply 17 by 23."


# Gemini API
# ----------------------------------------------------------------------------------------------------------------
def gemini_response(parts: list[dict]) -> dict:
    return {
        "candidates": [{"content": {"role": "model", "parts": parts}, "finishReason": "STOP"}],
        "usageMetadata": {"promptTokenCount": 10, "candidatesTokenCount": 5, "thoughtsTokenCount": 2},
    }


THOUGHT_PART = {"text": "Multiply 17 by 23.", "thought": True}


def thinking_config(body: dict) -> dict:
    "Get thinking config from Gemini request body with keys in snake case"
    config = body["generationConfig"]["thinkingConfig"]
    return {re.sub(r"(?<!^)(?=[A-Z])", "_", key).lower(): value for key, value in config.items()}


@pytest.mark.parametrize(
    "effort, expected_thinking_level",
    [
        (None, None),
        ("none", "LOW"),
        ("low", "LOW"),
        ("medium", "MEDIUM"),
        ("high", "HIGH"),
        ("xhigh", "XHIGH"),
        ("max", "XHIGH"),
    ],  # fmt: skip
)
def test_gemini_includes_thoughts_with_configured_thinking_level(model_api, effort, expected_thinking_level):
    # Arrange
    model_api.reply_json(gemini_response([THOUGHT_PART, {"text": "391"}]))

    # Act
    response = gemini_send_message_to_model(MESSAGES, API_KEY, "gemini-test", effort=effort)

    # Assert
    generation_config = model_api.body["generationConfig"]
    assert thinking_config(model_api.body).get("include_thoughts") is True
    assert thinking_config(model_api.body).get("thinking_level") == expected_thinking_level
    assert not SAMPLING_PARAMS & generation_config.keys()
    assert response.text == "391"
    assert response.thought == "Multiply 17 by 23."


def test_gemini_includes_thoughts_with_structured_output(model_api):
    # Arrange
    model_api.reply_json(gemini_response([THOUGHT_PART, {"text": '{"answer": 391}'}]))

    # Act
    response = gemini_send_message_to_model(
        MESSAGES, API_KEY, "gemini-test", response_type="json_object", response_schema=Answer
    )

    # Assert
    generation_config = model_api.body["generationConfig"]
    assert generation_config["responseMimeType"] == "application/json"
    assert generation_config["responseSchema"]["required"] == ["answer"]
    assert thinking_config(model_api.body) == {"include_thoughts": True}
    assert json.loads(response.text) == {"answer": 391}
    assert response.thought == "Multiply 17 by 23."


@pytest.mark.asyncio
async def test_gemini_streams_thoughts_with_configured_thinking_level(model_api):
    # Arrange
    in_progress = gemini_response([THOUGHT_PART])
    in_progress["candidates"][0].pop("finishReason")
    model_api.reply_sse([in_progress, gemini_response([{"text": "391"}])])

    # Act
    text, thought = await collect(converse_gemini(MESSAGES, "gemini-test", API_KEY, effort="high"))

    # Assert
    generation_config = model_api.body["generationConfig"]
    assert thinking_config(model_api.body) == {"include_thoughts": True, "thinking_level": "HIGH"}
    assert not SAMPLING_PARAMS & generation_config.keys()
    assert text == "391"
    assert thought == "Multiply 17 by 23."


# Multi-Turn Tool Use
# ----------------------------------------------------------------------------------------------------------------
LOOKUP_TOOL = ToolDefinition(
    name="lookup",
    description="Look up number stored under key.",
    schema={"type": "object", "properties": {"key": {"type": "string"}}, "required": ["key"]},
)


def research_with_tools(model_type: ChatModel.ModelType, tool_turns: int) -> ResponseWithThought:
    """
    Call model with lookup tool in a loop like research mode. Reply to model with result of each tool call.
    Persist research iterations as JSON between turns like interrupted research runs.
    """
    chat_model = ChatModelFactory(
        name="test-model", model_type=model_type, ai_model_api=AiModelApiFactory(api_key=API_KEY, api_base_url=None)
    )
    iterations: list[ResearchIteration] = []
    for turn in range(tool_turns + 1):
        history = construct_iteration_history(iterations, "Sum numbers under keys alpha, bravo and charlie.")
        messages = generate_chatml_messages_with_context(
            "", chat_history=history, system_message="Be terse.", model_type=model_type
        )
        response = send_message_to_model(chat_model, messages, "text", None, [LOOKUP_TOOL], tracer={})
        if turn == tool_turns:
            return response
        for idx, call in enumerate(json.loads(response.text)):
            iteration = ResearchIteration(
                query=call,
                summarizedResult=f"Number under {call['args']['key']}",
                raw_response=response.raw_content if idx == 0 else None,
            )
            iterations.append(ResearchIteration(**json.loads(json.dumps(iteration.to_dict()))))


def openai_function_call(call_id: str, key: str) -> dict:
    return {
        "type": "function_call",
        "id": f"fc_{call_id}",
        "call_id": call_id,
        "name": "lookup",
        "arguments": json.dumps({"key": key}),
        "status": "completed",
        "async": False,
    }


@pytest.mark.django_db
def test_openai_responses_api_replays_reasoning_and_tool_calls_across_turns(model_api):
    # Arrange
    reasoning_2 = REASONING_ITEM | {"id": "rs_2"}
    model_api.reply_json(
        openai_response(
            [REASONING_ITEM, openai_function_call("call_1", "alpha"), openai_function_call("call_2", "bravo")]
        )
    )
    model_api.reply_json(openai_response([reasoning_2, openai_function_call("call_3", "charlie")]))
    model_api.reply_json(openai_response([message_item("15")]))

    # Act
    response = research_with_tools(ChatModel.ModelType.OPENAI, tool_turns=2)

    # Assert
    # Replay output items in order, with aliased field names and without status rejected as input
    replayed_call = {"type": "function_call", "name": "lookup", "async": False}
    replayed_result = {"type": "function_call_output"}
    assert model_api.body["input"][1:] == [
        REASONING_ITEM,
        replayed_call | {"id": "fc_call_1", "call_id": "call_1", "arguments": '{"key": "alpha"}'},
        replayed_call | {"id": "fc_call_2", "call_id": "call_2", "arguments": '{"key": "bravo"}'},
        replayed_result | {"call_id": "call_1", "output": "Number under alpha"},
        replayed_result | {"call_id": "call_2", "output": "Number under bravo"},
        reasoning_2,
        replayed_call | {"id": "fc_call_3", "call_id": "call_3", "arguments": '{"key": "charlie"}'},
        replayed_result | {"call_id": "call_3", "output": "Number under charlie"},
    ]
    assert response.text == "15"


def anthropic_tool_use(call_id: str, key: str):
    return (
        {"type": "tool_use", "id": call_id, "name": "lookup", "input": {}},
        [{"type": "input_json_delta", "partial_json": json.dumps({"key": key})}],
    )


@pytest.mark.django_db
def test_anthropic_replays_thinking_and_tool_calls_across_turns(model_api):
    # Arrange
    model_api.reply_sse(
        anthropic_events(
            [THINKING_BLOCK, anthropic_tool_use("toolu_1", "alpha"), anthropic_tool_use("toolu_2", "bravo")]
        ),
        named=True,
    )
    model_api.reply_sse(anthropic_events([THINKING_BLOCK, anthropic_tool_use("toolu_3", "charlie")]), named=True)
    model_api.reply_sse(anthropic_events([text_block("15")]), named=True)

    # Act
    response = research_with_tools(ChatModel.ModelType.ANTHROPIC, tool_turns=2)

    # Assert
    thinking = {"type": "thinking", "thinking": "Multiply 17 by 23.", "signature": "sig"}
    tool_use = {"type": "tool_use", "name": "lookup"}
    assert [message["content"] for message in model_api.body["messages"] if message["role"] == "assistant"] == [
        [
            thinking,
            tool_use | {"id": "toolu_1", "input": {"key": "alpha"}},
            tool_use | {"id": "toolu_2", "input": {"key": "bravo"}},
        ],
        [thinking, tool_use | {"id": "toolu_3", "input": {"key": "charlie"}}],
    ]
    assert response.text == "15"


def gemini_function_call(call_id: str, key: str) -> dict:
    signature = base64.b64encode(f"signature for {call_id}".encode()).decode()
    return {"functionCall": {"id": call_id, "name": "lookup", "args": {"key": key}}, "thoughtSignature": signature}


@pytest.mark.django_db
def test_gemini_replays_thoughts_and_tool_calls_with_signatures_across_turns(model_api):
    # Arrange
    model_api.reply_json(
        gemini_response(
            [THOUGHT_PART, gemini_function_call("call_1", "alpha"), gemini_function_call("call_2", "bravo")]
        )
    )
    model_api.reply_json(gemini_response([THOUGHT_PART, gemini_function_call("call_3", "charlie")]))
    model_api.reply_json(gemini_response([{"text": "15"}]))

    # Act
    response = research_with_tools(ChatModel.ModelType.GOOGLE, tool_turns=2)

    # Assert
    assert [content["parts"] for content in model_api.body["contents"] if content["role"] == "model"] == [
        [THOUGHT_PART, gemini_function_call("call_1", "alpha"), gemini_function_call("call_2", "bravo")],
        [THOUGHT_PART, gemini_function_call("call_3", "charlie")],
    ]
    assert response.text == "15"


# Chat Model Configuration
# ----------------------------------------------------------------------------------------------------------------
@pytest.mark.django_db
@pytest.mark.parametrize(
    "model_type, effort_in_request",
    [
        (ChatModel.ModelType.OPENAI, lambda body: body["reasoning"].get("effort")),
        (ChatModel.ModelType.ANTHROPIC, lambda body: body.get("output_config", {}).get("effort")),
        (ChatModel.ModelType.GOOGLE, lambda body: thinking_config(body).get("thinking_level", "").lower() or None),
    ],
)
@pytest.mark.parametrize("default_effort, expected_effort", [(None, None), ("high", "high")])
def test_chat_model_default_effort_sent_to_model_api(
    model_api, model_type, effort_in_request, default_effort, expected_effort
):
    # Arrange
    chat_model = ChatModelFactory(
        name="test-model",
        model_type=model_type,
        default_effort=default_effort,
        ai_model_api=AiModelApiFactory(api_key=API_KEY, api_base_url=None),
    )
    if model_type == ChatModel.ModelType.OPENAI:
        model_api.reply_json(openai_response([message_item("391")]))
    elif model_type == ChatModel.ModelType.ANTHROPIC:
        model_api.reply_sse(anthropic_events([text_block("391")]), named=True)
    else:
        model_api.reply_json(gemini_response([{"text": "391"}]))

    # Act
    response = send_message_to_model(chat_model, MESSAGES, "text", None, None, tracer={})

    # Assert
    assert effort_in_request(model_api.body) == expected_effort
    assert response.text == "391"


# Anthropic Message Formatting
# ----------------------------------------------------------------------------------------------------------------
class TestFormatMessagesForAnthropic:
    def test_consecutive_system_messages_are_both_extracted(self):
        # Arrange
        raw_messages = [
            ChatMessage(role="system", content="System prompt one."),
            ChatMessage(role="system", content="System prompt two."),
            ChatMessage(role="user", content="Hello"),
        ]

        # Act
        formatted_messages, system = anthropic_utils.format_messages_for_anthropic(raw_messages)

        # Assert
        assert "System prompt one." in system[0]["text"]
        assert "System prompt two." in system[0]["text"]
        assert [message["role"] for message in formatted_messages] == ["user"]
        # Input messages must be left untouched
        assert [message.role for message in raw_messages] == ["system", "system", "user"]

    def test_system_message_followed_by_user_is_extracted(self):
        # Arrange
        raw_messages = [
            ChatMessage(role="system", content="Be terse."),
            ChatMessage(role="user", content="What is 17*23?"),
            ChatMessage(role="assistant", content="391"),
        ]

        # Act
        formatted_messages, system = anthropic_utils.format_messages_for_anthropic(raw_messages)

        # Assert
        assert system == [{"type": "text", "text": "Be terse.", "cache_control": {"type": "ephemeral"}}]
        assert [message["role"] for message in formatted_messages] == ["user", "assistant"]
        assert formatted_messages[0]["content"] == [{"type": "text", "text": "What is 17*23?"}]

    def test_list_content_system_message_is_extracted(self):
        # Arrange
        raw_messages = [
            ChatMessage(
                role="system",
                content=[{"type": "text", "text": "Part one."}, {"type": "text", "text": "Part two."}],
            ),
            ChatMessage(role="user", content="Hello"),
        ]

        # Act
        formatted_messages, system = anthropic_utils.format_messages_for_anthropic(raw_messages)

        # Assert
        assert system[0]["text"] == "Part one.\nPart two."
        assert [message["role"] for message in formatted_messages] == ["user"]

    def test_no_system_messages_leaves_system_unset(self):
        # Arrange
        raw_messages = [ChatMessage(role="user", content="Hello")]

        # Act
        formatted_messages, system = anthropic_utils.format_messages_for_anthropic(raw_messages)

        # Assert
        assert system is None
        assert formatted_messages == [{"role": "user", "content": [{"type": "text", "text": "Hello"}]}]
