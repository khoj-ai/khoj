import asyncio
import datetime
import logging
import os
from typing import Optional
from urllib.parse import urlparse

from fastapi import APIRouter, Depends, HTTPException
from starlette.authentication import requires
from starlette.config import Config
from starlette.requests import Request
from starlette.responses import RedirectResponse, Response
from starlette.status import HTTP_302_FOUND

from khoj.app.settings import DISABLE_HTTPS, KHOJ_DOMAIN
from khoj.database.adapters import (
    acreate_khoj_token,
    aget_or_create_user_by_email,
    aget_or_create_verified_user_by_email,
    aget_user_validated_by_email_verification_code,
    delete_khoj_token,
    get_khoj_tokens,
    get_or_create_user,
)
from khoj.routers.email import is_user_email_enabled, send_magic_link_email, send_welcome_email
from khoj.routers.helpers import (
    EmailAttemptRateLimiter,
    IpAttemptRateLimiter,
    MagicLinkForm,
    get_next_url,
    update_telemetry_state,
)
from khoj.utils import state
from khoj.utils.helpers import in_debug_mode

logger = logging.getLogger(__name__)

auth_router = APIRouter()

GOOGLE_OAUTH_PROVIDER = "google"
GENERIC_OAUTH_PROVIDER = "oidc"
GENERIC_OAUTH_PROVIDER_NAME = os.getenv("GENERIC_OAUTH_PROVIDER_NAME") or "SSO"


def get_configured_base_url() -> str:
    scheme = "http" if DISABLE_HTTPS else "https"
    configured_domain = KHOJ_DOMAIN.strip().rstrip("/")
    parsed_domain = urlparse(configured_domain)
    if parsed_domain.scheme and parsed_domain.netloc:
        scheme = parsed_domain.scheme
        configured_domain = parsed_domain.netloc
    return f"{scheme}://{configured_domain}/"


def register_generic_oauth_provider():
    "Register OpenID Connect provider configured via GENERIC_OAUTH_* env vars, if any"
    issuer = os.getenv("GENERIC_OAUTH_ISSUER")
    client_id = os.getenv("GENERIC_OAUTH_CLIENT_ID")
    client_secret = os.getenv("GENERIC_OAUTH_CLIENT_SECRET")
    if not (issuer and client_id and client_secret):
        return None

    return oauth.register(
        name=GENERIC_OAUTH_PROVIDER,
        client_id=client_id,
        client_secret=client_secret,
        server_metadata_url=f"{issuer.rstrip('/')}/.well-known/openid-configuration",
        client_kwargs={"scope": "openid email profile"},
    )


if not state.anonymous_mode:
    missing_requirements = []
    from authlib.integrations.starlette_client import OAuth, OAuthError
    from google.auth.transport import requests as google_requests
    from google.oauth2 import id_token

    if (
        not is_user_email_enabled()
        and (not os.environ.get("GOOGLE_CLIENT_ID") or not os.environ.get("GOOGLE_CLIENT_SECRET"))
        and not os.environ.get("GENERIC_OAUTH_ISSUER")
    ):
        missing_requirements += [
            "Set your EMAIL_HOST, RESEND_API_KEY, GOOGLE_CLIENT_ID and GOOGLE_CLIENT_SECRET or GENERIC_OAUTH_* as environment variables"
        ]
    if missing_requirements:
        requirements_string = "\n   - " + "\n   - ".join(missing_requirements)
        error_msg = f"🚨 Start Khoj with --anonymous-mode flag or to enable authentication:{requirements_string}"
        logger.error(error_msg)

    config = Config(environ=os.environ)

    oauth = OAuth(config)

    CONF_URL = "https://accounts.google.com/.well-known/openid-configuration"
    oauth.register(
        name=GOOGLE_OAUTH_PROVIDER,
        server_metadata_url=CONF_URL,
        client_kwargs={"scope": "openid email profile"},
        authorize_params={"prompt": "select_account"},
    )
    generic_oauth = register_generic_oauth_provider()


def get_oauth_client(provider: str):
    if provider == GOOGLE_OAUTH_PROVIDER:
        return oauth.google
    if provider == GENERIC_OAUTH_PROVIDER and generic_oauth:
        return generic_oauth
    raise HTTPException(status_code=404, detail="Unknown sign in provider")


def get_oauth_callback_url(request: Request, provider: str) -> str:
    # Google callback stays at /auth/redirect to match existing Google OAuth client configs
    if provider == GOOGLE_OAUTH_PROVIDER:
        callback_url = str(request.url_for("auth"))
    else:
        callback_url = str(request.url_for("auth", provider=provider))
    if not DISABLE_HTTPS:
        callback_url = callback_url.replace("http://", "https://", 1)
    return callback_url


@auth_router.api_route("/login", methods=["GET", "POST"])
@auth_router.api_route("/login/{provider}", methods=["GET", "POST"])
async def login(request: Request, provider: str = GOOGLE_OAUTH_PROVIDER):
    client = get_oauth_client(provider)
    request.session["oauth_next_url"] = get_next_url(request)
    return await client.authorize_redirect(request, get_oauth_callback_url(request, provider))


@auth_router.post("/magic")
async def login_magic_link(
    request: Request,
    form: MagicLinkForm,
    email_limiter=Depends(EmailAttemptRateLimiter(requests=10, window=60 * 60 * 24, slug="magic_link_login_by_email")),
    ip_limiter=Depends(IpAttemptRateLimiter(requests=20, window=60 * 60, slug="magic_link_login_by_ip")),
):
    if request.user.is_authenticated:
        # Clear the session if user is already authenticated
        request.session.pop("user", None)

    # Get/create user if valid email address
    check_deliverability = state.billing_enabled and not in_debug_mode()
    user, is_new = await aget_or_create_user_by_email(form.email, check_deliverability=check_deliverability)
    if not user:
        raise HTTPException(status_code=404, detail="Invalid email address. Please fix before trying again.")

    # Send email with magic link
    unique_id = user.email_verification_code
    await send_magic_link_email(user.email, unique_id, get_configured_base_url())
    if is_new:
        update_telemetry_state(
            request=request,
            telemetry_type="api",
            api="create_user__email",
            metadata={"server_id": str(user.uuid)},
        )
        logger.log(logging.INFO, f"🥳 New User Created: {user.uuid}")

    return Response(status_code=200)


@auth_router.get("/magic")
async def sign_in_with_magic_link(request: Request, code: str, email: str):
    user, code_is_expired = await aget_user_validated_by_email_verification_code(code, email)
    if not user:
        return Response(status_code=401)

    if code_is_expired:
        request.session["user"] = {}
        return Response(status_code=403)

    request.session["user"] = {"email": user.email}
    return RedirectResponse(url="/")


@auth_router.post("/token")
@requires(["authenticated"], redirect="login_page")
async def generate_token(request: Request, token_name: Optional[str] = None):
    "Generate API token for given user"
    if token_name:
        token = await acreate_khoj_token(user=request.user.object, name=token_name)
    else:
        token = await acreate_khoj_token(user=request.user.object)
    return {
        "token": token.token,
        "name": token.name,
    }


@auth_router.get("/token")
@requires(["authenticated"], redirect="login_page")
def get_tokens(request: Request):
    "Get API tokens enabled for given user"
    tokens = get_khoj_tokens(user=request.user.object)
    return tokens


@auth_router.delete("/token")
@requires(["authenticated"], redirect="login_page")
async def delete_token(request: Request, token: str):
    "Delete API token for given user"
    return await delete_khoj_token(user=request.user.object, token=token)


def is_email_verified(claims: dict) -> bool:
    "Check if the identity provider asserts the email address in its claims is verified"
    return bool(claims.get("email")) and claims.get("email_verified") is True


async def sign_in_google_user(request: Request, idinfo: dict) -> bool:
    # Only link or create user by email address verified by Google
    if not is_email_verified(idinfo):
        logger.warning("Google sign in failed. Email address not verified by Google")
        return False

    khoj_user = await get_or_create_user(idinfo)
    if not khoj_user:
        return False

    request.session["user"] = dict(idinfo)
    if datetime.timedelta(minutes=3) > (datetime.datetime.now(datetime.timezone.utc) - khoj_user.date_joined):
        asyncio.create_task(send_welcome_email(idinfo.get("name"), idinfo["email"]))
        update_telemetry_state(
            request=request,
            telemetry_type="api",
            api="create_user__google",
            metadata={"server_id": str(khoj_user.uuid)},
        )
        logger.log(logging.INFO, f"🥳 New User Created: {khoj_user.uuid}")
    return True


@auth_router.post("/redirect")
async def auth_post(request: Request):
    "Sign in with credential posted by Google One Tap"
    form = await request.form()
    next_url = get_next_url(request)

    csrf_token_cookie = request.cookies.get("g_csrf_token")
    if not csrf_token_cookie:
        logger.info("Missing CSRF token. Redirecting user to login page")
        return RedirectResponse(url=next_url)
    csrf_token_body = form.get("g_csrf_token")
    if not csrf_token_body:
        logger.info("Missing CSRF token body. Redirecting user to login page")
        return RedirectResponse(url=next_url)
    if csrf_token_cookie != csrf_token_body:
        return Response("Invalid CSRF token", status_code=400)

    try:
        idinfo = await asyncio.to_thread(
            id_token.verify_oauth2_token,
            form.get("credential"),
            google_requests.Request(),
            os.environ["GOOGLE_CLIENT_ID"],
        )
    except ValueError as e:
        logger.warning(f"Failed to verify Google credential: {e}")
        return Response(status_code=401)

    if not await sign_in_google_user(request, idinfo):
        return Response(status_code=401)
    return RedirectResponse(url=next_url, status_code=HTTP_302_FOUND)


async def sign_in_generic_oauth_user(request: Request, client, token: dict) -> bool:
    claims = dict(token["userinfo"])
    if "email" not in claims:
        # Some providers only return email claims from their userinfo endpoint
        userinfo = await client.userinfo(token=token)
        if userinfo.get("sub") == claims.get("sub"):
            claims.update(userinfo)

    # Only link or create user by email address verified by the provider
    if not is_email_verified(claims):
        logger.warning(f"{GENERIC_OAUTH_PROVIDER_NAME} sign in failed. Email address not verified by provider")
        return False

    khoj_user, is_new = await aget_or_create_verified_user_by_email(claims["email"])
    if not khoj_user:
        return False

    request.session["user"] = {"email": khoj_user.email}
    if is_new:
        update_telemetry_state(
            request=request,
            telemetry_type="api",
            api="create_user__oidc",
            metadata={"server_id": str(khoj_user.uuid)},
        )
        logger.log(logging.INFO, f"🥳 New User Created: {khoj_user.uuid}")
    return True


@auth_router.get("/redirect")
@auth_router.get("/redirect/{provider}")
async def auth(request: Request, provider: str = GOOGLE_OAUTH_PROVIDER):
    "Complete OAuth sign in started at /auth/login"
    client = get_oauth_client(provider)
    next_url = request.session.pop("oauth_next_url", "/")
    try:
        token = await client.authorize_access_token(request)
    except OAuthError as e:
        logger.warning(f"{provider} sign in failed: {e.error}")
        return RedirectResponse(url="/login", status_code=HTTP_302_FOUND)

    if not token.get("userinfo"):
        logger.error(f"Missing id_token in {provider} OAuth response")
        return RedirectResponse(url="/login", status_code=HTTP_302_FOUND)

    if provider == GOOGLE_OAUTH_PROVIDER:
        signed_in = await sign_in_google_user(request, dict(token["userinfo"]))
    else:
        signed_in = await sign_in_generic_oauth_user(request, client, token)
    if not signed_in:
        return RedirectResponse(url="/login", status_code=HTTP_302_FOUND)
    return RedirectResponse(url=next_url, status_code=HTTP_302_FOUND)


@auth_router.get("/logout")
async def logout(request: Request):
    request.session.pop("user", None)
    return RedirectResponse(url="/")


@auth_router.get("/oauth/metadata")
async def oauth_metadata(request: Request):
    "List configured OAuth sign in providers"
    providers = {}
    if os.environ.get("GOOGLE_CLIENT_ID"):
        providers[GOOGLE_OAUTH_PROVIDER] = {
            "name": "Google",
            "login_url": str(request.app.url_path_for("login")),
            "client_id": os.environ.get("GOOGLE_CLIENT_ID"),
            "redirect_uri": str(request.app.url_path_for("auth")),
        }
    if generic_oauth:
        providers[GENERIC_OAUTH_PROVIDER] = {
            "name": GENERIC_OAUTH_PROVIDER_NAME,
            "login_url": str(request.app.url_path_for("login", provider=GENERIC_OAUTH_PROVIDER)),
        }
    return providers
