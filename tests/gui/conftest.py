"""Run the real FastAPI frontend on a loopback socket for browser tests."""

import socket
import threading
import time
from collections.abc import Iterator
from contextlib import contextmanager
from pathlib import Path

import pytest
import uvicorn
from fastapi import FastAPI

from qg.web.editor import editor_app
from qg.web.queue import local_app

FIXTURES = Path(__file__).with_name("fixtures")


@contextmanager
def running_app(app: FastAPI, prefix: str = "") -> Iterator[str]:
    with socket.socket() as listener:
        listener.bind(("127.0.0.1", 0))
        port = listener.getsockname()[1]
        if prefix:
            mounted = FastAPI()
            mounted.mount(prefix, app)
            app = mounted
        server = uvicorn.Server(uvicorn.Config(app, log_level="warning"))
        runner = threading.Thread(target=server.run, kwargs={"sockets": [listener]}, daemon=True)
        runner.start()
        try:
            deadline = time.monotonic() + 10
            while not server.started and runner.is_alive() and time.monotonic() < deadline:
                time.sleep(0.02)
            if not server.started:
                raise RuntimeError("The qg browser test server did not start.")
            yield f"http://127.0.0.1:{port}{prefix}/"
        finally:
            server.should_exit = True
            runner.join(timeout=5)


@pytest.fixture
def local_url(monkeypatch, tmp_path):
    monkeypatch.setattr("qg.artifacts.ARTIFACTS_DIR", tmp_path / "audit")
    with running_app(local_app()) as url:
        yield url


@pytest.fixture
def preview_url():
    with running_app(editor_app(), "/queue-gen-editor") as url:
        yield url


@pytest.fixture
def portal_url(request, monkeypatch, tmp_path):
    pytest.importorskip("bfabric")
    from qg.web.portal import portal_app
    from tests.gui._fake_bfabric import build_test_session

    launch = dict(getattr(request, "param", {}))
    scenario = launch.pop("scenario", "")
    session = build_test_session(FIXTURES / "bfabric" / scenario, **launch)
    monkeypatch.setattr("qg.bfabric_utils._TEST_SESSION_FACTORY", lambda _: session)
    monkeypatch.setattr("qg.artifacts.ARTIFACTS_DIR", tmp_path / "audit")
    monkeypatch.setenv("QG_CACHE_DIR", str(tmp_path))
    cache = tmp_path / session.instance_slug
    cache.mkdir()
    (cache / "bfabric_container.csv").write_bytes((FIXTURES / "projects.csv").read_bytes())
    with running_app(portal_app(authenticate=False), "/queue-gen") as url:
        yield url
