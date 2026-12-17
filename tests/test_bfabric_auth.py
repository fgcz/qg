"""Regression tests for the BfabricUser ↔ scope["meta"] round-trip.

Marimo >= 0.23.4 coerces ``scope["user"]`` into a `{username, is_authenticated,
display_name}` dict before exposing it to cells (PR #9406), which destroys the
`BfabricUser` we need at render time. The fix stashes
``user._session_data.model_dump()`` in ``scope["meta"]["bfabric_session_data"]``
and ``resolve_app_session`` rebuilds the user from there. This test pins both
ends of that path so an upstream change cannot silently break authentication
again.
"""

import asyncio
import json
from http.cookies import SimpleCookie
from pathlib import Path
from runpy import run_module
from types import SimpleNamespace
from unittest.mock import MagicMock

import pytest
from fastapi.testclient import TestClient
from starlette.requests import Request

pytest.importorskip("bfabric_asgi_auth")  # core install (no qg[bfabric]) skips this module

from bfabric.rest.token_data import TokenData  # noqa: E402
from bfabric_asgi_auth.session_data import SessionData  # noqa: E402
from bfabric_asgi_auth.token_validation.strategy import TokenValidationSuccess  # noqa: E402
from bfabric_asgi_auth.user import BfabricUser  # noqa: E402

from qg.apps._bfabric_auth import _InjectMetaMiddleware  # noqa: E402
from qg.bfabric_utils import AppSession, SessionError, resolve_app_session  # noqa: E402
from tests.gui._fake_bfabric import build_test_session  # noqa: E402

pytestmark = pytest.mark.bfabric

_SESSION_KWARGS = {
    "bfabric_instance": "https://fgcz-bfabric-test.uzh.ch/bfabric",
    "bfabric_auth_login": "alice",
    "bfabric_auth_password": "x" * 32,
    "entity_class": "Container",
    "entity_id": 12345,
    "job_id": 999,
    "application_id": 401,
}


def _run_coro(coro) -> None:
    """Drive a coroutine to completion regardless of the ambient event loop.

    Plain ``asyncio.run`` raises ``RuntimeError`` if a loop is already running in
    this thread — which happens when these tests run after the Playwright GUI
    suite (its sync API leaves a loop installed on the main thread). Running on a
    fresh loop in a dedicated thread keeps the test order-independent.
    """
    try:
        asyncio.get_running_loop()
    except RuntimeError:
        asyncio.run(coro)
        return

    import threading

    error: list[BaseException] = []

    def _target() -> None:
        try:
            asyncio.run(coro)
        except BaseException as exc:  # noqa: BLE001 — re-raised on the calling thread below
            error.append(exc)

    thread = threading.Thread(target=_target)
    thread.start()
    thread.join()
    if error:
        raise error[0]


def _drive_inject_meta(user: object) -> dict:
    """Run `_InjectMetaMiddleware` against a synthetic HTTP scope and return scope['meta']."""
    inner_called = []

    async def inner(scope, receive, send):
        inner_called.append(scope)

    scope = {"type": "http", "user": user}
    mw = _InjectMetaMiddleware(inner, app_config=MagicMock(name="app_config"))
    _run_coro(mw(scope, MagicMock(), MagicMock()))
    assert inner_called, "downstream app was never invoked"
    return inner_called[0]["meta"]


def test_inject_meta_stashes_session_data_for_bfabric_user() -> None:
    user = BfabricUser(SessionData(**_SESSION_KWARGS))
    meta = _drive_inject_meta(user)

    assert meta["bfabric_session_data"] == _SESSION_KWARGS
    assert "app_config" in meta


def test_inject_meta_skips_non_bfabric_user() -> None:
    """A starlette SimpleUser (from `marimo run` without auth) must not produce session data."""

    class _SimpleUser:
        is_authenticated = True
        display_name = "anon"

    meta = _drive_inject_meta(_SimpleUser())
    assert "bfabric_session_data" not in meta


def test_resolve_app_session_rebuilds_user_from_meta(monkeypatch: pytest.MonkeyPatch) -> None:
    """End-to-end: middleware stashes -> resolve_app_session rebuilds -> AppSession reflects user."""
    user = BfabricUser(SessionData(**_SESSION_KWARGS))
    meta = _drive_inject_meta(user)

    monkeypatch.setattr("qg.bfabric_utils._check_is_employee", lambda *_a, **_k: True)
    monkeypatch.setattr("qg.bfabric_utils.make_feeder_client", lambda *_a, **_k: MagicMock(name="feeder"))
    monkeypatch.setattr(
        "qg.bfabric_utils.make_feeder_uploader",
        lambda *_a, **_k: MagicMock(name="uploader"),
    )

    request = Request({"type": "http", "meta": meta})
    session = resolve_app_session(request, allow_unauthenticated=False)

    assert isinstance(session, AppSession)
    assert session.is_employee is True
    assert session.entity_class == "Container"
    assert session.entity_id == 12345
    assert session.application_id == 401
    assert session.base_url.rstrip("/") == _SESSION_KWARGS["bfabric_instance"].rstrip("/")
    assert session.instance_slug == "fgcz-bfabric-test.uzh.ch"
    assert "alice" in session.banner_message


def test_resolve_app_session_raises_when_meta_missing_session() -> None:
    """No stashed session data → must raise SessionError, never silently render unauthenticated."""
    request = SimpleNamespace(meta={"app_config": MagicMock()})
    with pytest.raises(SessionError):
        resolve_app_session(request, allow_unauthenticated=False)


@pytest.mark.parametrize(
    ("entrypoint", "prefix", "employee", "status"),
    [
        ("bfabric_app", "/queue-gen-v2", True, 200),
        ("bfabric_app", "/queue-gen-v2", False, 200),
        ("bfabric_app_editor", "/queue-gen-v2-editor", True, 200),
        ("bfabric_app_editor", "/queue-gen-v2-editor", False, 403),
    ],
)
def test_bfabric_launch_at_portal_prefix(monkeypatch, entrypoint, prefix, employee, status):
    fixtures = Path(__file__).parent / "gui" / "fixtures" / "bfabric"
    session = build_test_session(fixtures, is_employee=employee, entity_id=37180)
    authenticated = TokenValidationSuccess(
        token_data=TokenData(
            job_id=999,
            application_id=401,
            entity_class="Order",
            entity_id=37180,
            user="alice",
            user_ws_password="x" * 32,
            token_expires="2099-01-01T00:00:00Z",
            web_service_user=True,
            caller=_SESSION_KWARGS["bfabric_instance"],
            environment="test",
        )
    )

    async def validate(token):
        assert token.get_secret_value() == "synthetic-launch"
        return authenticated

    monkeypatch.setenv("QG_MOUNT_PATH", prefix)
    monkeypatch.setenv("VALIDATION_BFABRIC_INSTANCE", _SESSION_KWARGS["bfabric_instance"])
    monkeypatch.setenv("SUPPORTED_BFABRIC_INSTANCES", json.dumps([_SESSION_KWARGS["bfabric_instance"]]))
    monkeypatch.setenv("FEEDER_USER_CREDENTIALS", "{}")
    monkeypatch.setattr("qg.apps._bfabric_auth.create_bfabric_validator", lambda **_: validate)
    monkeypatch.setattr(BfabricUser, "get_bfabric_client", lambda _: session.client)
    monkeypatch.setattr("qg.bfabric_utils.make_feeder_client", lambda *_: session.client)
    monkeypatch.setattr("qg.bfabric_utils._check_is_employee", lambda *_: employee)
    monkeypatch.setattr("qg.bfabric_utils.make_feeder_uploader", lambda *_: session.feeder_uploader)

    app = run_module(f"qg.apps.{entrypoint}")["app"]
    with TestClient(app, base_url=f"https://portal.test{prefix}/", root_path=prefix) as client:
        assert client.get("api/bootstrap").status_code == 401
        landing = client.get("landing", params={"token": "synthetic-launch"}, follow_redirects=False)
        assert landing.status_code == 302
        assert landing.headers["location"] == f"{prefix}/"
        cookies = SimpleCookie(landing.headers["set-cookie"])
        (cookie,) = cookies.values()
        assert cookie["path"] == prefix
        assert cookie["secure"]
        assert client.get("").status_code == 200

        bootstrap = client.get("api/bootstrap")
        assert bootstrap.status_code == status, bootstrap.text
        if entrypoint == "bfabric_app":
            assert bootstrap.json()["launch_id"] == 37180
            assert bootstrap.json()["employee"] is employee
            assert client.get("api/orders").status_code == (200 if employee else 403)
        elif employee:
            assert bootstrap.json()["editor_mode"] == "review"
