from copy import deepcopy
from types import SimpleNamespace
from unittest.mock import AsyncMock, patch

import pytest
import tiktoken
from langchain_core.messages.chat import ChatMessage
from pydantic import BaseModel

from khoj.database.models import ChatMessageModel, Context
from khoj.processor.conversation import utils
from khoj.processor.conversation.openai import gpt
from khoj.processor.conversation.openai.utils import (
    format_message_for_api,
    get_structured_output_support,
    supports_tool_calling,
)
from khoj.processor.conversation.utils import StructuredOutputSupport
from khoj.routers import helpers as router_helpers
from khoj.utils.helpers import ToolDefinition, convert_image_data_uri


class TestTruncateMessage:
    max_prompt_size = 40
    model_name = "gpt-4o-mini"
    encoder = tiktoken.encoding_for_model(model_name)

    def test_truncate_message_all_small(self):
        # Arrange
        chat_history = generate_chat_history(50)

        # Act
        truncated_chat_history = utils.truncate_messages(chat_history, self.max_prompt_size, self.model_name)
        tokens = sum([utils.count_tokens(message.content, self.encoder) for message in truncated_chat_history])

        # Assert
        # Verify certain properties of the truncated chat history
        assert len(truncated_chat_history) < 50
        assert len(truncated_chat_history) > 5
        assert tokens <= self.max_prompt_size

    def test_truncate_message_only_oldest_big(self):
        # Arrange
        chat_history = generate_chat_history(5)
        big_chat_message = ChatMessage(role="user", content=generate_content(100, suffix="Question?"))
        chat_history.insert(0, big_chat_message)

        # Act
        truncated_chat_history = utils.truncate_messages(chat_history, self.max_prompt_size, self.model_name)
        tokens = sum([utils.count_tokens(message.content, self.encoder) for message in truncated_chat_history])

        # Assert
        # Verify certain properties of the truncated chat history
        assert len(truncated_chat_history) == 5
        assert tokens <= self.max_prompt_size

    def test_truncate_message_with_image(self):
        # Arrange
        image_content_item = {"type": "image_url", "image_url": {"url": "placeholder"}}
        content_list = [{"type": "text", "text": f"{index}"} for index in range(100)]
        content_list += [image_content_item, {"type": "text", "text": "Question?"}]
        big_chat_message = ChatMessage(role="user", content=content_list)
        copy_big_chat_message = deepcopy(big_chat_message)
        chat_history = [big_chat_message]
        initial_tokens = sum([utils.count_tokens(message.content, self.encoder) for message in chat_history])

        # Act
        truncated_chat_history = utils.truncate_messages(chat_history, self.max_prompt_size, self.model_name)
        final_tokens = sum([utils.count_tokens(message.content, self.encoder) for message in truncated_chat_history])

        # Assert
        # Verify certain properties of the truncated chat history
        assert truncated_chat_history[0] != copy_big_chat_message, "Original message should be modified"
        assert truncated_chat_history[0].content[-1]["text"] == "Question?", "Query should be preserved"
        assert initial_tokens > self.max_prompt_size, "Initial tokens should be greater than max prompt size"
        assert final_tokens <= self.max_prompt_size, "Truncated message should be within max prompt size"

    def test_truncate_message_with_content_list(self):
        # Arrange
        chat_history = generate_chat_history(5)
        content_list = [{"type": "text", "text": f"{index}"} for index in range(100)]
        content_list += [{"type": "text", "text": "Question?"}]
        big_chat_message = ChatMessage(role="user", content=content_list)
        copy_big_chat_message = deepcopy(big_chat_message)
        chat_history.append(big_chat_message)
        initial_tokens = sum([utils.count_tokens(message.content, self.encoder) for message in chat_history])

        # Act
        truncated_chat_history = utils.truncate_messages(chat_history, self.max_prompt_size, self.model_name)
        final_tokens = sum([utils.count_tokens(message.content, self.encoder) for message in truncated_chat_history])

        # Assert
        # Verify certain properties of the truncated chat history
        assert len(truncated_chat_history) == 1, (
            "Only most recent message should be present as it itself is larger than context size"
        )
        assert len(truncated_chat_history[0].content) < len(copy_big_chat_message.content), (
            "message content list should be modified"
        )
        assert truncated_chat_history[0].content[-1]["text"] == "Question?", "Query should be preserved"
        assert initial_tokens > self.max_prompt_size, "Initial tokens should be greater than max prompt size"
        assert final_tokens <= self.max_prompt_size, "Truncated message should be within max prompt size"

    def test_truncate_message_first_large(self):
        # Arrange
        chat_history = generate_chat_history(5)
        big_chat_message = ChatMessage(role="user", content=generate_content(100, suffix="Question?"))
        copy_big_chat_message = big_chat_message.model_copy()
        chat_history.append(big_chat_message)
        initial_tokens = sum([utils.count_tokens(message.content, self.encoder) for message in chat_history])

        # Act
        truncated_chat_history = utils.truncate_messages(chat_history, self.max_prompt_size, self.model_name)
        final_tokens = sum([utils.count_tokens(message.content, self.encoder) for message in truncated_chat_history])

        # Assert
        # Verify certain properties of the truncated chat history
        assert len(truncated_chat_history) == 1, (
            "Only most recent message should be present as it itself is larger than context size"
        )
        assert truncated_chat_history[-1] != copy_big_chat_message, "Original message should be modified"
        assert truncated_chat_history[-1].content[0]["text"].endswith("\nQuestion?"), "Query should be preserved"
        assert initial_tokens > self.max_prompt_size, "Initial tokens should be greater than max prompt size"
        assert final_tokens <= self.max_prompt_size, "Truncated message should be within max prompt size"

    def test_truncate_message_large_system_message_first(self):
        # Arrange
        chat_history = generate_chat_history(5)
        chat_history[0].role = "system"  # Mark the first message as system message
        big_chat_message = ChatMessage(role="user", content=generate_content(100, suffix="Question?"))
        copy_big_chat_message = big_chat_message.model_copy()

        chat_history.append(big_chat_message)
        initial_tokens = sum([utils.count_tokens(message.content, self.encoder) for message in chat_history])

        # Act
        truncated_chat_history = utils.truncate_messages(chat_history, self.max_prompt_size, self.model_name)
        final_tokens = sum([utils.count_tokens(message.content, self.encoder) for message in truncated_chat_history])

        # Assert
        # Verify certain properties of the truncated chat history
        assert len(truncated_chat_history) == 2, "Expected system message + last big message after truncation"
        assert truncated_chat_history[-1] != copy_big_chat_message, "Original message should be modified"
        assert truncated_chat_history[-1].content[0]["text"].endswith("\nQuestion?"), "Query should be preserved"
        assert initial_tokens > self.max_prompt_size, "Initial tokens should be greater than max prompt size"
        assert final_tokens <= self.max_prompt_size, "Final tokens should be within max prompt size"

    def test_truncate_single_large_non_system_message(self):
        # Arrange
        big_chat_message = ChatMessage(role="user", content=generate_content(100, suffix="Question?"))
        copy_big_chat_message = big_chat_message.model_copy()
        chat_messages = [big_chat_message]
        initial_tokens = sum([utils.count_tokens(message.content, self.encoder) for message in chat_messages])

        # Act
        truncated_chat_history = utils.truncate_messages(chat_messages, self.max_prompt_size, self.model_name)
        final_tokens = sum([utils.count_tokens(message.content, self.encoder) for message in truncated_chat_history])

        # Assert
        # Verify certain properties of the truncated chat history
        assert initial_tokens > self.max_prompt_size, "Initial tokens should be greater than max prompt size"
        assert final_tokens <= self.max_prompt_size, "Final tokens should be within max prompt size"
        assert len(truncated_chat_history) == 1, (
            "Only most recent message should be present as it itself is larger than context size"
        )
        assert truncated_chat_history[0] != copy_big_chat_message, "Original message should be modified"
        assert truncated_chat_history[0].content[0]["text"].endswith("\nQuestion?"), "Query should be preserved"

    def test_truncate_single_large_question(self):
        # Arrange
        big_chat_message_content = [{"type": "text", "text": " ".join(["hi"] * (self.max_prompt_size + 1))}]
        big_chat_message = ChatMessage(role="user", content=big_chat_message_content)
        copy_big_chat_message = big_chat_message.model_copy()
        chat_messages = [big_chat_message]
        initial_tokens = sum([utils.count_tokens(message.content, self.encoder) for message in chat_messages])

        # Act
        truncated_chat_history = utils.truncate_messages(chat_messages, self.max_prompt_size, self.model_name)
        final_tokens = sum([utils.count_tokens(message.content, self.encoder) for message in truncated_chat_history])

        # Assert
        # Verify certain properties of the truncated chat history
        assert initial_tokens > self.max_prompt_size, "Initial tokens should be greater than max prompt size"
        assert final_tokens <= self.max_prompt_size, "Final tokens should be within max prompt size"
        assert len(truncated_chat_history) == 1, (
            "Only most recent message should be present as it itself is larger than context size"
        )
        assert truncated_chat_history[0] != copy_big_chat_message, "Original message should be modified"


class TestLoadComplexJson:
    def test_load_complex_raw_json_string(self):
        # Arrange
        raw_json = r"""{"key": "value with unescaped " and unescaped \' and escaped \" and escaped \\'"}"""
        expected_json = {"key": "value with unescaped \" and unescaped \\' and escaped \" and escaped \\'"}

        # Act
        parsed_json = utils.load_complex_json(raw_json)

        # Assert
        assert parsed_json == expected_json

    def test_load_complex_json_with_python_code(self):
        # Arrange
        raw_json = r"""{"python": "import os\nvalue = \"\"\"\nfirst line of "text"\nsecond line of 'text'\n\"\"\"\nprint(value)"}"""
        expected_json = {
            "python": 'import os\nvalue = """\nfirst line of "text"\nsecond line of \'text\'\n"""\nprint(value)'
        }

        # Act
        parsed_json = utils.load_complex_json(raw_json)

        # Assert
        assert parsed_json == expected_json

    def test_load_complex_json_inline(self):
        # Arrange
        raw_json = """
    {"key1": "value1", "key2": "value2"}plain text suffix
    """
        expected_json = {
            "key1": "value1",
            "key2": "value2",
        }

        # Act
        parsed_json = utils.load_complex_json(raw_json)

        # Assert
        assert parsed_json == expected_json


class TestConstructChatHistoryForOperator:
    def test_keeps_most_recent_turns(self):
        # Arrange
        conversation_log = []
        for turn in range(1, 6):
            conversation_log += [
                ChatMessageModel(by="you", message=f"question {turn}"),
                ChatMessageModel(by="khoj", message=f"answer {turn}"),
            ]

        # Act
        chat_history = utils.construct_chat_history_for_operator(conversation_log, n=6)

        # Assert
        assert [message.content for message in chat_history if message.role == "assistant"] == [
            "answer 3",
            "answer 4",
            "answer 5",
        ]
        assert chat_history[0].content == [{"type": "text", "text": "question 3"}]


class TestGenerateChatmlMessagesWithContext:
    def test_includes_note_references_from_chat_history(self):
        # Arrange
        chat_history = [
            ChatMessageModel(by="you", message="What did I plan?"),
            ChatMessageModel(
                by="khoj", message="A trip.", context=[Context(compiled="Trip to Lisbon", file="plans.org")]
            ),
        ]

        # Act
        messages = utils.generate_chatml_messages_with_context("When?", chat_history=chat_history)

        # Assert
        prompt = str([message.content for message in messages])
        assert "# URI: file://plans.org" in prompt
        assert "## Trip to Lisbon" in prompt

    def test_keeps_most_recent_turns_when_history_exceeds_lookback(self):
        # Arrange: 150 turns exceed the 240-message lookback window for a 60000 token prompt
        chat_history = []
        for turn in range(150):
            chat_history += [
                ChatMessageModel(by="you", message=f"question {turn}"),
                ChatMessageModel(by="khoj", message=f"answer {turn}"),
            ]

        # Act
        messages = utils.generate_chatml_messages_with_context(
            user_message="latest question",
            chat_history=chat_history,
            max_prompt_size=60000,
            model_name="gpt-4o",
        )

        # Assert: the newest turns are kept in chronological order and the oldest are dropped
        prompt = str([message.content for message in messages])
        assert "question 149" in prompt
        assert "answer 149" in prompt
        assert "question 0" not in prompt
        assert prompt.index("question 149") < prompt.index("latest question")


class TestGetStructuredOutputSupport:
    deepseek_api_base_url = "https://api.deepseek.com/v1"

    def test_deepseek_chat_supports_object_output(self):
        # deepseek-chat supports json_object (not json_schema) for structured output
        assert (
            get_structured_output_support("deepseek-chat", self.deepseek_api_base_url) == StructuredOutputSupport.OBJECT
        )

    def test_deepseek_reasoner_still_supports_no_structured_output(self):
        # deepseek-reasoner remains gated to NONE
        assert (
            get_structured_output_support("deepseek-reasoner", self.deepseek_api_base_url)
            == StructuredOutputSupport.NONE
        )

    def test_non_deepseek_openai_model_still_supports_tool_output(self):
        # Ensure the default OpenAI path is unchanged
        assert get_structured_output_support("gpt-4o", "https://api.openai.com/v1") == StructuredOutputSupport.TOOL

    def test_deepseek_chat_supports_tool_calling_and_json_object(self):
        assert supports_tool_calling("deepseek-chat", self.deepseek_api_base_url) is True
        assert supports_tool_calling("deepseek-reasoner", self.deepseek_api_base_url) is False

        class SampleSchema(BaseModel):
            answer: str

        sample_tool = ToolDefinition(
            name="search_notes",
            description="Search notes",
            schema={"type": "object", "properties": {"query": {"type": "string"}}, "required": ["query"]},
        )

        with patch.object(gpt, "completion_with_backoff") as mock_complete:
            gpt.openai_send_message_to_model(
                messages=[],
                api_key="test-key",
                model="deepseek-chat",
                tools=[sample_tool],
                api_base_url=self.deepseek_api_base_url,
            )
            tool_kwargs = mock_complete.call_args.kwargs["model_kwargs"]
            assert len(tool_kwargs["tools"]) == 1
            assert tool_kwargs["tools"][0]["function"]["name"] == "search_notes"
            assert tool_kwargs["tools"][0]["function"]["strict"] is False
            assert "response_format" not in tool_kwargs

            gpt.openai_send_message_to_model(
                messages=[],
                api_key="test-key",
                model="deepseek-chat",
                response_type="json_object",
                response_schema=SampleSchema,
                api_base_url=self.deepseek_api_base_url,
            )
            json_kwargs = mock_complete.call_args.kwargs["model_kwargs"]
            assert json_kwargs["response_format"] == {"type": "json_object"}
            assert "tools" not in json_kwargs


class TestImageMessageFormattingAndVisionFallback:
    def test_http_image_url_preserved_for_openai_compatible_api(self):
        image_url = "https://images.example.com/user/1/sample.webp"
        assert convert_image_data_uri(image_url, target_format="png") == image_url

        msg = ChatMessage(
            role="user",
            content=[
                {"type": "text", "text": "What is in this image?"},
                {"type": "image_url", "image_url": {"url": image_url}},
            ],
        )
        formatted = format_message_for_api(
            [msg],
            model_name="accounts/fireworks/routers/deepseek-v4p1-flash-1214-ultrafast",
            api_base_url="https://api.fireworks.ai/inference/v1",
        )
        assert formatted[0]["content"][1]["image_url"]["url"] == image_url

    @pytest.mark.asyncio
    async def test_vision_fallback_skips_non_vision_models(self):
        text_only_model = SimpleNamespace(
            id=1, name="text-only", model_type="openai", tokenizer=None, vision_enabled=False
        )
        failing_vision_model = SimpleNamespace(
            id=2, name="vision-primary", model_type="anthropic", tokenizer=None, vision_enabled=True
        )
        healthy_vision_model = SimpleNamespace(
            id=3, name="vision-fallback", model_type="openai", tokenizer=None, vision_enabled=True
        )

        attempted = []

        def fake_send_message_to_model(chat_model, **kwargs):
            attempted.append(chat_model.name)
            if chat_model.name == "vision-primary":
                raise RuntimeError("404 model not found")
            return "ok"

        with (
            patch.object(
                router_helpers.ConversationAdapters, "aget_default_chat_model", AsyncMock(return_value=text_only_model)
            ),
            patch.object(
                router_helpers.ConversationAdapters,
                "aget_vision_enabled_config",
                AsyncMock(return_value=failing_vision_model),
            ),
            patch.object(
                router_helpers.ConversationAdapters, "aget_chat_model_slot", AsyncMock(return_value="chat_default")
            ),
            patch.object(
                router_helpers.ConversationAdapters,
                "aget_chat_models_with_fallbacks",
                AsyncMock(return_value=[text_only_model, healthy_vision_model]),
            ),
            patch.object(router_helpers.ConversationAdapters, "aget_max_context_size", AsyncMock(return_value=8192)),
            patch.object(router_helpers, "is_retryable_exception", return_value=True),
            patch.object(router_helpers, "send_message_to_model", side_effect=fake_send_message_to_model),
        ):
            result = await router_helpers.send_message_to_model_wrapper(
                query="describe this",
                query_images=["https://images.example.com/1.webp"],
            )

        assert result == "ok"
        assert attempted == ["vision-primary", "vision-fallback"]


def generate_content(count, suffix=""):
    return [{"type": "text", "text": " ".join([f"{index}" for index, _ in enumerate(range(count))]) + "\n" + suffix}]


def generate_chat_history(count):
    return [
        ChatMessage(role="user" if index % 2 == 0 else "assistant", content=[{"type": "text", "text": f"{index}"}])
        for index, _ in enumerate(range(count))
    ]
