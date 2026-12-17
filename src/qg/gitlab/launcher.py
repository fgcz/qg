"""Launcher: git pull + start queue/editor apps."""

from __future__ import annotations

import os
import subprocess
from pathlib import Path
from typing import Annotated

import cyclopts
from loguru import logger

from qg.apps.launcher_local import serve
from qg.config_models.loader import _DEFAULT_CONFIG_DIR
from qg.gitlab._git import find_repo_root
from qg.web.editor import editor_app


def _git_pull(repo_root: Path) -> None:
    """Run git pull --ff-only, logging the result."""
    try:
        result = subprocess.run(
            ["git", "pull", "--ff-only"],
            cwd=repo_root,
            capture_output=True,
            text=True,
            timeout=30,
        )
        if result.returncode == 0:
            output = result.stdout.strip()
            if "Already up to date" in output:
                logger.info("Git: already up to date")
            else:
                logger.info("Git: updated\n{}", output)
        else:
            logger.warning("Git pull failed (continuing anyway): {}", result.stderr.strip())
    except subprocess.TimeoutExpired:
        logger.warning("Git pull timed out after 30s (continuing anyway)")
    except FileNotFoundError:
        logger.warning("Git not found on PATH (continuing anyway)")


def _pull_configs() -> None:
    repo_root = find_repo_root(Path(__file__).parent)
    logger.info("Repository root: {}", repo_root)
    _git_pull(repo_root)


def launch_queue_app() -> None:
    """Start the B-Fabric queue generator."""
    cli = cyclopts.App(help="Start the B-Fabric queue generator.")

    @cli.default
    def run(
        *,
        config_dir: Annotated[Path | None, cyclopts.Parameter(name=["--config-dir", "-c"])] = None,
        all_projects: bool = False,
        container_type: bool = False,
        pull: bool = True,
        host: str = "127.0.0.1",
        port: int | None = None,
        browser: bool = True,
    ) -> None:
        from qg.web.portal import portal_app

        dev_mode = os.environ.get("QG_ALLOW_UNAUTHENTICATED") == "1"
        if dev_mode and host not in {"localhost", "127.0.0.1", "::1"}:
            raise ValueError("Unauthenticated B-Fabric development mode requires a loopback address.")
        if pull:
            _pull_configs()
        app = portal_app(
            config_dir,
            all_projects=all_projects,
            container_type=container_type,
            authenticate=not dev_mode,
            allow_unauthenticated=dev_mode,
            mount_path="/",
        )
        serve(app, host=host, port=port, browser=browser)

    cli()


def launch_config_editor() -> None:
    """Start the config editor."""
    cli = cyclopts.App(help="Start the qg configuration editor.")

    @cli.default
    def run(
        *,
        config_dir: Annotated[Path, cyclopts.Parameter(name=["--config-dir", "-c"])] = _DEFAULT_CONFIG_DIR,
        no_review: bool = False,
        preview_only: bool = False,
        pull: bool = True,
        host: str = "127.0.0.1",
        port: int | None = None,
        browser: bool = True,
    ) -> None:
        dev_mode = os.environ.get("QG_ALLOW_UNAUTHENTICATED") == "1"
        if dev_mode and host not in {"localhost", "127.0.0.1", "::1"}:
            raise ValueError("Unauthenticated B-Fabric development mode requires a loopback address.")
        if pull and not preview_only:
            _pull_configs()
        mode = "preview" if preview_only else "save" if no_review else "review"
        app = editor_app(
            config_dir,
            mode=mode,
            authenticate=not dev_mode,
            allow_unauthenticated=dev_mode,
            mount_path="/",
        )
        serve(app, host=host, port=port, browser=browser, preview_dir=config_dir if preview_only else None)

    cli()
