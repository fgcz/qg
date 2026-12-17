"""Configuration editor endpoints and revision checks."""

import hashlib
import json
import re
from dataclasses import asdict
from pathlib import Path
from threading import Lock
from typing import Annotated, Literal

import polars as pl
from fastapi import Depends, FastAPI, HTTPException, Request
from fastapi.responses import JSONResponse
from pydantic import BaseModel

from qg.apps import editor_core
from qg.config_models.loader import _DEFAULT_CONFIG_DIR, ConfigValidationError, QGConfiguration, qg_configuration
from qg.config_models.positions import get_grid_position_converter
from qg.utils import get_position_function
from qg.web.server import web_app

EditorMode = Literal["preview", "save", "review"]
_SAVE_LOCK = Lock()


class EditorDraft(BaseModel):
    tables: editor_core.TableStore
    toml: editor_core.TomlStore
    methods: editor_core.MethodStore
    revision: str
    description: str = ""

    def configuration(self) -> QGConfiguration:
        for key in self.methods:
            if re.fullmatch(r"[A-Za-z0-9_. -]+/[A-Za-z0-9_. -]+", key) is None or ".." in key.split("/"):
                raise HTTPException(422, "Methods table names must be a technology and instrument.")
        try:
            config = editor_core.build_config_from_payload(
                self.tables,
                self.toml,
                self.methods,
                preserve_comments=True,
            )
        except editor_core.EditorValidationError:
            raise
        except (KeyError, TypeError, ValueError, ConfigValidationError, pl.exceptions.PolarsError) as exc:
            raise HTTPException(422, str(exc)) from exc
        for instrument in config.instruments.instruments:
            path = Path(instrument.methods_file)
            if ".." in path.parts or "\\" in instrument.methods_file:
                raise HTTPException(422, "Methods files must stay in core/methods.")
        return config


def _revision(serialized: dict[str, str]) -> str:
    return hashlib.sha256(json.dumps(serialized, sort_keys=True).encode()).hexdigest()


def _verify_revision(draft: EditorDraft, original: dict[str, str]) -> None:
    if _revision(original) != draft.revision:
        raise HTTPException(409, "The configuration changed since you loaded it. Copy your edits before reloading.")


def _review_settings_error() -> str:
    from qg.gitlab.settings import load_gitlab_settings

    try:
        load_gitlab_settings()
    except (FileNotFoundError, ValueError) as exc:
        return str(exc)
    return ""


def _position_examples(config: QGConfiguration, overview: editor_core.TableRows) -> dict[str, str]:
    examples = {}
    for sampler_name, layout_name, format_name in dict.fromkeys(
        (row["sampler"], row["plate_layout"], row["output_format"]) for row in overview
    ):
        sampler = config.samplers.get_sampler(sampler_name)
        layout = config.plate_layouts.get_layout(layout_name)
        fmt = config.output_formats.get_format(format_name)
        key = f"{sampler_name}/{layout_name}/{format_name}"
        try:
            row, col, tray = layout.rows[0], layout.cols[0], str(sampler.trays[0])
            alpha = get_position_function(sampler.position_fun)(row, col)
            converted = get_grid_position_converter(fmt.grid_position_conversion, layout).convert_grid_position(alpha)
            grid = fmt.grid_position_format.format(row=row, col=col, grid_position=converted)
            if fmt.tray_format:
                tray = fmt.tray_format.format(tray=tray)
            examples[key] = fmt.position_format.format(tray=tray, grid_position=grid)
        except (ValueError, KeyError, IndexError) as exc:
            examples[key] = f"Could not format example: {exc}"
    return examples


def _projection(config: QGConfiguration, draft: editor_core.EditorState) -> dict:
    overview = sorted(draft.overview, key=lambda row: json.dumps(row, sort_keys=True))
    return {
        "overview": overview,
        "settings": {"samplers": config.samplers.to_dict(), "patterns": config.queue_patterns.to_dict()},
        "qc_layouts_well": draft.tables["qc_layouts_well"],
        "qc_layouts_tip": draft.tables["qc_layouts_tip"],
        "methods": draft.methods,
        "method_options": draft.method_options,
        "position_examples": _position_examples(config, overview),
    }


class EditorService:
    def __init__(self, config_dir: Path, mode: EditorMode) -> None:
        self.config_dir = config_dir
        self.mode = mode

    def _read(self) -> QGConfiguration:
        qg_configuration.cache_clear()
        return qg_configuration(self.config_dir)

    def bootstrap(self, login: str) -> dict:
        with _SAVE_LOCK:
            config = self._read()
            draft = editor_core.initial_editor_state(config)
            revision = _revision(config.serialize_all())
            projection = _projection(config, draft)
        return {
            "mode": "editor",
            "editor_mode": self.mode,
            "login": login,
            "revision": revision,
            "review_error": _review_settings_error() if self.mode == "review" else "",
            "settings": projection["settings"],
            "projection": projection,
            **asdict(draft),
        }

    def save(self, draft: EditorDraft) -> dict:
        with _SAVE_LOCK:
            original = self._read().serialize_all()
            _verify_revision(draft, original)
            config = draft.configuration()
            root = self.config_dir.resolve()
            if any(not (root / file).resolve().is_relative_to(root) for file in config.serialize_all()):
                raise HTTPException(422, "Configuration files must stay inside the selected configuration directory.")
            try:
                written = config.write_all(self.config_dir, original_contents=original)
            except OSError as exc:
                raise HTTPException(
                    500, "Configuration write failed. Check the current files before retrying."
                ) from exc
            saved = self._read()
            revision = _revision(saved.serialize_all())
            projection = _projection(saved, editor_core.initial_editor_state(saved))
        return {
            "message": f"Saved {len(written)} changed file(s)." if written else "No configuration files changed.",
            "written": written,
            "projection": projection,
            "revision": revision,
        }

    def review(self, draft: EditorDraft, login: str) -> dict:
        from gitlab.exceptions import GitlabError

        from qg.gitlab.config_bridge import submit_config_changes

        if not draft.description.strip():
            raise HTTPException(422, "Enter a change description.")
        with _SAVE_LOCK:
            original = self._read().serialize_all()
            _verify_revision(draft, original)
            edited = draft.configuration().serialize_all()
        try:
            url = submit_config_changes(original, edited, login, draft.description)
        except (FileNotFoundError, ValueError) as exc:
            raise HTTPException(422, str(exc)) from exc
        except GitlabError as exc:
            raise HTTPException(
                502, "GitLab did not confirm the review request. Check for a merge request before retrying."
            ) from exc
        return {"message": "Merge request created." if url else "No configuration files changed.", "url": url}


def editor_app(
    config_dir: Path = _DEFAULT_CONFIG_DIR,
    *,
    mode: EditorMode = "preview",
    authenticate: bool = True,
    allow_unauthenticated: bool = False,
    mount_path: str = "/queue-gen-editor",
) -> FastAPI:
    app = web_app()
    service = EditorService(config_dir, mode)

    @app.exception_handler(editor_core.EditorValidationError)
    def invalid_draft(_request: Request, exc: editor_core.EditorValidationError):
        return JSONResponse(
            status_code=422,
            content={"detail": str(exc), "issues": [asdict(issue) for issue in exc.issues]},
        )

    def employee_login(request: Request) -> str:
        return _editor_login(request, mode, allow_unauthenticated)

    if mode != "preview" and authenticate:
        from qg.apps._bfabric_auth import apply_bfabric_auth

        apply_bfabric_auth(app, app_name="queue-gen-editor", mount_path=mount_path)

    @app.get("/api/bootstrap")
    def bootstrap(login: Annotated[str, Depends(employee_login)]):
        return service.bootstrap(login)

    @app.post("/api/editor/validate")
    def validate(draft: EditorDraft, _login: Annotated[str, Depends(employee_login)]):
        config = draft.configuration()
        return {
            "message": "Configuration is valid.",
            "projection": _projection(config, editor_core.initial_editor_state(config)),
        }

    if mode == "save":

        @app.post("/api/editor/save")
        def save(draft: EditorDraft, _login: Annotated[str, Depends(employee_login)]):
            return service.save(draft)

    if mode == "review":

        @app.post("/api/editor/review")
        def review(draft: EditorDraft, login: Annotated[str, Depends(employee_login)]):
            return service.review(draft, login)

    return app


def _editor_login(request: Request, mode: EditorMode, allow_unauthenticated: bool) -> str:
    if mode == "preview":
        return ""
    from qg.web.portal import session_for

    session = session_for(request, allow_unauthenticated=allow_unauthenticated)
    if not session.is_employee:
        raise HTTPException(403, "The config editor is restricted to FGCZ employees.")
    return session.client.auth.login
