import json
import os
import socketserver
import tempfile
import threading
from http.server import BaseHTTPRequestHandler, HTTPServer

import pytest
import pytz
from apscheduler.schedulers.background import BackgroundScheduler
from django_apscheduler.jobstores import DjangoJobStore
from fastapi.testclient import TestClient

from khoj.routers.helpers import schedule_automation
from khoj.utils import state
from tests.helpers import AiModelApiFactory, ChatModelFactory, get_chat_api_key


@pytest.fixture(autouse=True)
def setup_scheduler():
    state.scheduler = BackgroundScheduler()
    state.scheduler.add_jobstore(DjangoJobStore(), "default")
    state.scheduler.start()
    yield
    state.scheduler.shutdown()


def create_test_automation(client: TestClient) -> str:
    """Helper function to create a test automation and return its ID."""
    state.anonymous_mode = True
    ChatModelFactory(
        name="gemini-2.5-flash", model_type="google", ai_model_api=AiModelApiFactory(api_key=get_chat_api_key("google"))
    )
    params = {
        "q": "test automation",
        "crontime": "0 0 * * *",
    }
    response = client.post("/api/automation", params=params)
    assert response.status_code == 200
    return response.json()["id"]


@pytest.mark.django_db(transaction=True)
@pytest.mark.skipif(not get_chat_api_key("google"), reason="Requires GEMINI_API_KEY to be set")
def test_create_automation(client: TestClient):
    """Test that creating an automation works as expected."""
    # Arrange
    state.anonymous_mode = True
    ChatModelFactory(
        name="gemini-2.5-flash", model_type="google", ai_model_api=AiModelApiFactory(api_key=get_chat_api_key("google"))
    )
    params = {
        "q": "test automation",
        "crontime": "0 0 * * *",
    }

    # Act
    response = client.post("/api/automation", params=params)

    # Assert
    assert response.status_code == 200
    response_json = response.json()
    assert response_json["scheduling_request"] == "test automation"
    assert response_json["crontime"] == "0 0 * * *"


@pytest.mark.django_db(transaction=True)
@pytest.mark.skipif(not get_chat_api_key("google"), reason="Requires GEMINI_API_KEY to be set")
def test_get_automations(client: TestClient):
    """Test that getting a list of automations works."""
    automation_id = create_test_automation(client)

    # Act
    response = client.get("/api/automation")

    # Assert
    assert response.status_code == 200
    automations = response.json()
    assert isinstance(automations, list)
    assert len(automations) > 0
    assert any(a["id"] == automation_id for a in automations)


@pytest.mark.django_db(transaction=True)
@pytest.mark.skipif(not get_chat_api_key("google"), reason="Requires GEMINI_API_KEY to be set")
def test_delete_automation(client: TestClient):
    """Test that deleting an automation works."""
    automation_id = create_test_automation(client)

    # Act
    response = client.delete(f"/api/automation?automation_id={automation_id}")

    # Assert
    assert response.status_code == 200

    # Verify it's gone
    response = client.get("/api/automation")
    assert response.status_code == 200
    automations = response.json()
    assert not any(a["id"] == automation_id for a in automations)


@pytest.mark.django_db(transaction=True)
@pytest.mark.skipif(not get_chat_api_key("google"), reason="Requires GEMINI_API_KEY to be set")
def test_edit_automation(client: TestClient):
    """Test that editing an automation works."""
    automation_id = create_test_automation(client)

    edit_params = {
        "automation_id": automation_id,
        "q": "edited automation",
        "crontime": "0 1 * * *",
        "subject": "edited subject",
        "timezone": "UTC",
    }

    # Act
    response = client.put("/api/automation", params=edit_params)

    # Assert
    if response.status_code != 200:
        print(response.text)
    assert response.status_code == 200
    edited_automation = response.json()
    assert edited_automation["scheduling_request"] == "edited automation"
    assert edited_automation["crontime"] == "0 1 * * *"
    assert edited_automation["subject"] == "edited subject"


@pytest.mark.django_db(transaction=True)
@pytest.mark.skipif(not get_chat_api_key("google"), reason="Requires GEMINI_API_KEY to be set")
def test_trigger_automation(client: TestClient):
    """Test that triggering an automation works."""
    automation_id = create_test_automation(client)

    # Act
    response = client.post(f"/api/automation/trigger?automation_id={automation_id}")

    # Assert
    assert response.status_code == 200
    # NOTE: We are not testing the execution of the triggered job itself,
    # as that would require a more complex test setup with mocking.
    # A 200 response is sufficient to indicate that the trigger was received.
    assert response.text == "Automation triggered"


@pytest.mark.django_db(transaction=True)
@pytest.mark.skipif(not get_chat_api_key("google"), reason="Requires GEMINI_API_KEY to be set")
def test_edit_automation_without_timezone_falls_back_to_utc(client: TestClient):
    """Editing an automation without a timezone should reschedule it in UTC."""
    automation_id = create_test_automation(client)
    edit_params = {
        "automation_id": automation_id,
        "q": "edited automation",
        "crontime": "0 1 * * *",
        "subject": "edited subject",
    }

    # Act
    response = client.put("/api/automation", params=edit_params)

    # Assert
    assert response.status_code == 200, response.text
    edited_automation = response.json()
    assert edited_automation["crontime"] == "0 1 * * *"
    assert edited_automation["subject"] == "edited subject"
    assert state.scheduler.get_job(automation_id).next_run_time.astimezone(pytz.utc).hour == 1


class RecordingChatHandler(BaseHTTPRequestHandler):
    requests: list = []

    def do_POST(self):
        body = self.rfile.read(int(self.headers["Content-Length"]))
        RecordingChatHandler.requests.append((self.path, self.headers.get("Authorization"), json.loads(body)))
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.end_headers()
        # Empty response skips the notify decision, which needs a chat model
        self.wfile.write(json.dumps({"response": ""}).encode())

    def log_message(self, *args):
        pass


@pytest.mark.django_db(transaction=True)
@pytest.mark.parametrize("bind", ["tcp", "unix_socket"])
def test_scheduled_chat_calls_configured_server_address(bind, default_user, monkeypatch):
    """Scheduled automation chat should call the server address from its config."""
    # Arrange: start a chat API server bound like the khoj server config
    if bind == "tcp":
        server = HTTPServer(("127.0.0.1", 0), RecordingChatHandler)
        monkeypatch.setattr(state, "host", "0.0.0.0")
        monkeypatch.setattr(state, "port", server.server_port)
        monkeypatch.setattr(state, "socket", None)
    else:
        socket_path = os.path.join(tempfile.mkdtemp(), "khoj.sock")
        server = socketserver.UnixStreamServer(socket_path, RecordingChatHandler)
        monkeypatch.setattr(state, "socket", socket_path)
    threading.Thread(target=server.serve_forever, daemon=True).start()
    monkeypatch.setattr(state, "anonymous_mode", False)
    RecordingChatHandler.requests = []

    # Automation created via a different host than the server address
    calling_url = "http://other-host.invalid:6666/api/automation?q=remind%20me&city=Paris"
    job = schedule_automation(
        "/automated_task say hi", "Hi", "0 0 1 1 *", "UTC", "remind me", default_user, calling_url, None
    )

    # Act: run the saved automation job like the scheduler does
    try:
        saved_job = state.scheduler.get_job(job.id)
        saved_job.func(*saved_job.args, **saved_job.kwargs)
    finally:
        server.shutdown()
        server.server_close()

    # Assert
    assert len(RecordingChatHandler.requests) == 1
    path, authorization, payload = RecordingChatHandler.requests[0]
    assert path == "/api/chat?client=khoj"
    assert authorization.startswith("Bearer ")
    assert payload == {"q": "/automated_task say hi", "city": "Paris"}
