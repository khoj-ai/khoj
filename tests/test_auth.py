from urllib.parse import parse_qs, urlparse

import pytest
from fastapi import FastAPI
from fastapi.testclient import TestClient

from khoj.configure import configure_middleware, configure_routes
from khoj.database.adapters import MAX_EMAIL_VERIFICATION_ATTEMPTS
from khoj.database.models import GoogleUser, KhojUser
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
    return claims


@pytest.fixture
def generic_oauth(monkeypatch):
    "Configure generic OpenID Connect provider with faked server responses"
    from khoj.routers import auth

    monkeypatch.setenv("GENERIC_OAUTH_ISSUER", "https://idp.example.com")
    monkeypatch.setenv("GENERIC_OAUTH_CLIENT_ID", "client-id")
    monkeypatch.setenv("GENERIC_OAUTH_CLIENT_SECRET", "client-secret")
    client = auth.register_generic_oauth_provider()
    monkeypatch.setattr(auth, "generic_oauth", client)

    claims = {"sub": "oidc-sub", "email": "OIDC-User@example.com", "email_verified": True}
    fake_oauth_server(monkeypatch, client, claims)
    return claims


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


@pytest.mark.django_db(transaction=True)
def test_generic_oauth_login_signs_in_user_with_verified_email(auth_client, generic_oauth):
    # Act
    metadata = auth_client.get("/auth/oauth/metadata").json()
    callback_url, callback_response = oauth_sign_in(auth_client, metadata["oidc"]["login_url"], next_path="/agents")

    # Assert
    assert metadata["oidc"] == {"name": "SSO", "login_url": "/auth/login/oidc"}
    assert callback_url.path == "/auth/redirect/oidc"
    assert callback_response.headers["location"] == "http://testserver/agents"
    assert KhojUser.objects.get(email="oidc-user@example.com").verified_email
    assert auth_client.get("/api/v1/user").json()["email"] == "oidc-user@example.com"


@pytest.mark.django_db(transaction=True)
@pytest.mark.parametrize(
    "provider_fixture, login_path", [("google_oauth", "/auth/login"), ("generic_oauth", "/auth/login/oidc")]
)
@pytest.mark.parametrize("email_verified", [False, "true", None])
def test_oauth_login_requires_verified_email(auth_client, request, provider_fixture, login_path, email_verified):
    # Arrange
    claims = request.getfixturevalue(provider_fixture)
    KhojUser.objects.create(username="existing", email=claims["email"].lower())
    claims["email_verified"] = email_verified

    # Act
    _, callback_response = oauth_sign_in(auth_client, login_path)

    # Assert
    assert callback_response.headers["location"] == "/login"
    assert auth_client.get("/api/v1/user").status_code == 403


def request_magic_link(auth_client, email: str) -> str:
    response = auth_client.post("/auth/magic", json={"email": email})
    assert response.status_code == 200
    return KhojUser.objects.get(email=email).email_verification_code


@pytest.mark.django_db(transaction=True)
def test_magic_link_wrong_code_returns_401_for_existing_and_unknown_email(auth_client):
    # Arrange
    code = request_magic_link(auth_client, "magic@example.com")
    wrong_code = f"{(int(code) + 1) % 1_000_000:06}"

    # Act & Assert
    assert auth_client.get("/auth/magic", params={"code": wrong_code, "email": "magic@example.com"}).status_code == 401
    assert auth_client.get("/auth/magic", params={"code": code, "email": "unknown@example.com"}).status_code == 401


@pytest.mark.django_db(transaction=True)
def test_magic_link_code_reused_on_resend_and_invalidated_after_failed_attempts(auth_client):
    # Arrange
    email, unnormalized_email = "magic@example.com", "Magic@Example.com"
    code = request_magic_link(auth_client, email)
    wrong_code = f"{(int(code) + 1) % 1_000_000:06}"

    # Act & Assert: Resend reuses the unexpired code without extending its expiry
    expiry = KhojUser.objects.get(email=email).email_verification_code_expiry
    assert request_magic_link(auth_client, email) == code
    assert KhojUser.objects.get(email=email).email_verification_code_expiry == expiry

    # Act & Assert: Code is invalidated after max failed attempts
    for _ in range(MAX_EMAIL_VERIFICATION_ATTEMPTS):
        params = {"code": wrong_code, "email": unnormalized_email}
        assert auth_client.get("/auth/magic", params=params).status_code == 401
    assert auth_client.get("/auth/magic", params={"code": code, "email": email}).status_code == 401

    # Act & Assert: Resend issues a new code that signs in the user
    new_code = request_magic_link(auth_client, email)
    response = auth_client.get("/auth/magic", params={"code": new_code, "email": email})
    assert response.status_code == 307
    assert auth_client.get("/api/v1/user").json()["email"] == email


@pytest.mark.django_db(transaction=True)
def test_magic_link_requests_are_rate_limited_by_ip(auth_client, monkeypatch):
    # Arrange
    monkeypatch.delenv("KHOJ_DEBUG", raising=False)
    monkeypatch.setattr(state, "billing_enabled", False)
    for i in range(20):
        request_magic_link(auth_client, f"magic{i}@example.com")

    # Act
    response = auth_client.post("/auth/magic", json={"email": "magic-next@example.com"})

    # Assert
    assert response.status_code == 429
