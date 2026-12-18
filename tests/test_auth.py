from urllib.parse import parse_qs, urlparse

import pytest
from fastapi import FastAPI
from fastapi.testclient import TestClient

from khoj.configure import configure_middleware, configure_routes
from khoj.database.models import GoogleUser
from khoj.utils import state


@pytest.fixture
def auth_client(monkeypatch):
    monkeypatch.setattr("khoj.routers.email.RESEND_API_KEY", None)
    state.anonymous_mode = False
    app = FastAPI()
    configure_routes(app)
    configure_middleware(app)
    return TestClient(app, follow_redirects=False)


def fake_oauth_server(monkeypatch, client, claims: dict):
    "Fake the OAuth server responses to the client"

    async def load_server_metadata():
        return {"authorization_endpoint": "https://idp.example.com/authorize"}

    async def fetch_access_token(**kwargs):
        return {"access_token": "access-token", "id_token": "id-token"}

    async def parse_id_token(token, nonce, **kwargs):
        return claims

    monkeypatch.setattr(client, "load_server_metadata", load_server_metadata)
    monkeypatch.setattr(client, "fetch_access_token", fetch_access_token)
    monkeypatch.setattr(client, "parse_id_token", parse_id_token)


def oauth_sign_in(auth_client, login_path: str, next_path: str = "/"):
    "Start OAuth sign in and follow the authorization server redirect back to the callback url"
    login_response = auth_client.get(login_path, params={"next": next_path})
    authorize_params = parse_qs(urlparse(login_response.headers["location"]).query)
    callback_url = urlparse(authorize_params["redirect_uri"][0])
    callback_response = auth_client.get(
        callback_url.path, params={"code": "code", "state": authorize_params["state"][0]}
    )
    return callback_url, callback_response


@pytest.fixture
def google_oauth(monkeypatch):
    from khoj.routers.auth import oauth

    claims = {"sub": "google-sub", "azp": "client-id", "email": "google-user@example.com", "email_verified": True}
    fake_oauth_server(monkeypatch, oauth.google, claims)


@pytest.mark.django_db(transaction=True)
def test_google_login_signs_in_user_and_redirects_to_next_url(auth_client, google_oauth):
    # Act
    callback_url, callback_response = oauth_sign_in(auth_client, "/auth/login", next_path="/agents")

    # Assert
    assert (callback_url.netloc, callback_url.path) == ("testserver", "/auth/redirect")
    assert callback_response.status_code == 302
    assert callback_response.headers["location"] == "http://testserver/agents"
    assert GoogleUser.objects.filter(sub="google-sub", user__email="google-user@example.com").exists()
    assert auth_client.get("/api/v1/user").json()["email"] == "google-user@example.com"


@pytest.mark.django_db(transaction=True)
def test_google_callback_with_unknown_state_redirects_to_login(auth_client, google_oauth):
    # Act
    response = auth_client.get("/auth/redirect", params={"code": "code", "state": "unknown"})

    # Assert
    assert response.status_code == 302
    assert response.headers["location"] == "/login"
    assert not GoogleUser.objects.exists()
