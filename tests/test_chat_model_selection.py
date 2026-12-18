import pytest
from asgiref.sync import sync_to_async

from khoj.database.adapters import ConversationAdapters
from khoj.database.models import ChatModel, ServerChatSettings
from khoj.utils import state
from tests.helpers import ChatModelFactory, UserFactory


@pytest.mark.anyio
@pytest.mark.django_db(transaction=True)
async def test_aget_default_chat_model_honors_chat_default_when_chat_advanced_unset():
    "Subscribed users, as on self-hosted servers with billing disabled, fall back to chat_default."
    prev_billing_enabled = state.billing_enabled
    prev_anonymous_mode = state.anonymous_mode
    state.billing_enabled = False
    state.anonymous_mode = False
    try:
        # Clean slate so the "first created chat model" fallback is deterministic.
        await ServerChatSettings.objects.all().adelete()
        await ChatModel.objects.all().adelete()

        user = await sync_to_async(UserFactory)(username="chat-default-test-user")
        # Create a decoy first, so the first created chat model fallback differs from chat_default
        decoy_model = await sync_to_async(ChatModelFactory)(name="decoy-model")
        default_model = await sync_to_async(ChatModelFactory)(name="chat-default-model")
        assert decoy_model.pk < default_model.pk

        # Only chat_default is configured; chat_advanced is unset.
        await sync_to_async(ServerChatSettings.objects.create)(chat_default=default_model)

        chat_model = await ConversationAdapters.aget_default_chat_model(user=user)

        assert chat_model.pk == default_model.pk
        assert chat_model.name == "chat-default-model"
    finally:
        state.billing_enabled = prev_billing_enabled
        state.anonymous_mode = prev_anonymous_mode
