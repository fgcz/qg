"""Exercise repeated qg-editor launches against real loopback listeners."""

import json
import re
import socket
import subprocess
import sys
import time
from urllib.request import urlopen


def _launcher_command(preferred_port: int) -> list[str]:
    script = f"""
from qg.apps import launcher_local
from qg.gitlab.launcher import launch_config_editor

launcher_local.PREFERRED_PORT = {preferred_port}
launch_config_editor()
"""
    return [sys.executable, "-c", script, "--preview-only", "--no-browser"]


def _active_url(process: subprocess.Popen, log_path) -> str:
    deadline = time.monotonic() + 15
    while process.poll() is None and time.monotonic() < deadline:
        log = log_path.read_text()
        if match := re.search(r"qg is running at (http://127\.0\.0\.1:\d+/)", log):
            return match[1]
        time.sleep(0.05)
    raise AssertionError(log_path.read_text())


def test_editor_preview_chooses_a_free_port_and_reuses_it(tmp_path):
    with socket.create_server(("127.0.0.1", 0)) as occupied:
        preferred = occupied.getsockname()[1]
        command = _launcher_command(preferred)
        logfile = tmp_path / "editor.log"
        with logfile.open("w") as output, subprocess.Popen(command, stdout=output, stderr=subprocess.STDOUT) as server:
            try:
                url = _active_url(server, logfile)
                assert url != f"http://127.0.0.1:{preferred}/"
                with urlopen(f"{url}api/bootstrap", timeout=5) as response:
                    assert json.load(response)["editor_mode"] == "preview"

                second = subprocess.run(command, capture_output=True, text=True, timeout=15)
                assert second.returncode == 0, second.stderr
                assert second.stdout.strip() == f"Editor preview already running at {url}"
                assert server.poll() is None
            finally:
                server.terminate()
                server.wait(timeout=5)
