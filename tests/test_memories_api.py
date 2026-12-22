from types import SimpleNamespace

import pytest
from fastapi.testclient import TestClient

from khoj.database.models import Agent, UserMemory
from khoj.utils import state
from tests.helpers import ChatModelFactory


@pytest.mark.django_db(transaction=True)
def test_update_memory_preserves_agent_scope(fastapi_app, api_user, monkeypatch):
    # Arrange
    state.anonymous_mode = False
    user = api_user.user
    agent = Agent.objects.create(
        name="Scoped Memory Agent",
        personality="Remembers only its own facts",
        chat_model=ChatModelFactory(),
    )
    memory = UserMemory.objects.create(
        user=user,
        agent=agent,
        raw="old agent fact",
        embeddings=[0.1] * 384,
    )
    created_at = memory.created_at
    embeddings_used = []
    monkeypatch.setattr(
        state,
        "embeddings_model",
        {"default": SimpleNamespace(embed_query=lambda text: embeddings_used.append(text) or [0.2] * 384)},
    )
    client = TestClient(fastapi_app)
    headers = {"Authorization": f"Bearer {api_user.token}"}

    # Act
    response = client.put(f"/api/memories/{memory.id}", headers=headers, json={"raw": "new agent fact"})

    # Assert
    assert response.status_code == 200
    assert response.json() == {"id": memory.id, "raw": "new agent fact"}
    assert embeddings_used == ["new agent fact"]
    updated_memory = UserMemory.objects.get(id=memory.id)
    assert updated_memory.agent_id == agent.id
    assert updated_memory.raw == "new agent fact"
    assert updated_memory.created_at == created_at
    assert UserMemory.objects.filter(user=user, raw="new agent fact").count() == 1
