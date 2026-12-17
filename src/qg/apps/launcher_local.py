"""Launch the local queue app and manage browser server startup."""

import errno
import hashlib
import socket
import sys
from contextlib import closing
from http.client import HTTPConnection, HTTPException
from pathlib import Path
from threading import Thread
from webbrowser import open as open_browser

import cyclopts
import uvicorn
from fastapi import FastAPI

from qg.logging_setup import configure_logging
from qg.web.queue import local_app
from qg.web.server import STATIC

PREFERRED_PORT = 2718
_LOOPBACK = {"localhost", "127.0.0.1", "::1"}
_LAUNCH_PATH = "/_qg/preview"


def _url(host: str, port: int) -> str:
    display_host = {"0.0.0.0": "127.0.0.1", "::": "::1"}.get(host, host)
    address = f"[{display_host}]" if ":" in display_host else display_host
    return f"http://{address}:{port}/"


def _same_preview(host: str, port: int, identity: str) -> bool:
    try:
        with closing(HTTPConnection(host, port, timeout=0.3)) as connection:
            connection.request("GET", _LAUNCH_PATH)
            response = connection.getresponse()
            return response.status == 200 and response.read(65) == identity.encode()
    except (HTTPException, OSError):
        return False


def _preview_identity(config_dir: Path) -> str:
    checkout = Path(__file__).resolve()
    frontend = (STATIC / "index.html").read_bytes() if (STATIC / "index.html").is_file() else b""
    location = f"{checkout}\0{config_dir.resolve()}\0".encode()
    return hashlib.sha256(location + frontend).hexdigest()


def _show_url(url: str, *, browser: bool, reused: bool = False) -> None:
    status = "Editor preview already running" if reused else "qg is running"
    print(f"{status} at {url}", flush=True)
    if browser and reused:
        open_browser(url)
    elif browser:
        Thread(target=open_browser, args=(url,), daemon=True).start()


class _BrowserServer(uvicorn.Server):
    def __init__(self, config: uvicorn.Config, url: str, browser: bool) -> None:
        super().__init__(config)
        self.url = url
        self.browser = browser

    async def startup(self, sockets: list[socket.socket] | None = None) -> None:
        await super().startup(sockets)
        if self.started:
            _show_url(self.url, browser=self.browser)


def serve(app: FastAPI, *, host: str, port: int | None, browser: bool, preview_dir: Path | None = None) -> None:
    """Keep the chosen socket open through startup and reuse a matching editor preview."""
    identity = _preview_identity(preview_dir) if preview_dir is not None and host in _LOOPBACK else ""
    if identity:
        from fastapi.responses import PlainTextResponse

        @app.get(_LAUNCH_PATH, include_in_schema=False, response_class=PlainTextResponse)
        def preview_identity() -> str:
            return identity

    candidates = (port,) if port is not None else (*range(PREFERRED_PORT, PREFERRED_PORT + 10), 0)
    family = socket.AF_INET6 if ":" in host else socket.AF_INET
    for candidate in candidates:
        try:
            listener = socket.create_server((host, candidate), family=family)
        except OSError as exc:
            if exc.errno != errno.EADDRINUSE:
                raise
            if identity and _same_preview(host, candidate, identity):
                _show_url(_url(host, candidate), browser=browser, reused=True)
                return
            if port is not None:
                raise SystemExit(f"Port {port} is in use. Choose a different --port or use --port 0.") from exc
            continue
        with listener:
            selected = listener.getsockname()[1]
            configure_logging()
            settings = uvicorn.Config(app, host=host, port=selected)
            _BrowserServer(settings, _url(host, selected), browser).run(sockets=[listener])
            return


def launch_local_app() -> None:
    cli = cyclopts.App(help="Start the standalone queue generator.")

    @cli.default
    def run(
        *,
        config_dir: Path | None = None,
        host: str = "127.0.0.1",
        port: int | None = None,
        browser: bool = True,
    ) -> None:
        serve(local_app(config_dir), host=host, port=port, browser=browser)

    cli(sys.argv[1:])


if __name__ == "__main__":
    launch_local_app()
