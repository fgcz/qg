"""Authenticated B-Fabric sample source and workunit sink."""

import re
from collections.abc import Callable
from dataclasses import dataclass
from pathlib import Path
from typing import Annotated

import polars as pl
from fastapi import APIRouter, Depends, FastAPI, HTTPException, Request
from loguru import logger
from pydantic import BaseModel, Field

from qg import __version__
from qg.apps._bfabric_auth import apply_bfabric_auth
from qg.apps.integrations.bfabric_workunit import gather_workunit_parameters
from qg.apps.queue_app_shared import generation_label
from qg.bfabric_samples import BfabricSampleSelection, SamplePlacement, SampleSource
from qg.bfabric_utils import AppSession, SessionError, resolve_app_session
from qg.cli.find_projects import ContainerCache
from qg.web.queue import QueueAccess, QueueDraft, QueueMode, QueueService, Run, queue_routes
from qg.web.server import web_app
from qg.web.state import Owner, State

_LAUNCH_CONTAINERS = {"Container", "Order", "Project"}


class OrderSource(BaseModel):
    container_ids: list[int] = Field(min_length=1, max_length=100)
    source: SampleSource


class SampleFilter(BaseModel):
    selection_id: str
    queue_type: QueueMode
    generations: list[int]
    plate_ids: list[int]
    plates_as_vials: bool = False


class PortalQueueDraft(QueueDraft):
    plates_as_vials: bool = False


class UploadTarget(BaseModel):
    container_id: int


def session_for(request: Request, *, allow_unauthenticated: bool) -> AppSession:
    try:
        return resolve_app_session(request, allow_unauthenticated=allow_unauthenticated)
    except SessionError as exc:
        raise HTTPException(403, exc.message) from exc


def _owner(session: AppSession, request: Request) -> Owner:
    meta = request.scope.get("meta", {}).get("bfabric_session_data", {})
    return (
        session.base_url,
        session.client.auth.login,
        str(session.application_id),
        str(session.is_employee),
        str(session.entity_class),
        str(session.entity_id),
        str(meta.get("job_id")),
    )


def _launch_id(session: AppSession) -> int | None:
    return session.entity_id if session.entity_class in _LAUNCH_CONTAINERS else None


def _require_employee(session: AppSession) -> None:
    if not session.is_employee:
        raise HTTPException(403, "This action requires FGCZ employee access.")


@dataclass(frozen=True)
class OrderSelection:
    containers: tuple[int, ...]
    selection: BfabricSampleSelection

    def samples(self, filters: SampleFilter) -> tuple[pl.DataFrame, SamplePlacement]:
        narrowed = self.selection.restricted_to_generations(filters.generations)
        if filters.plates_as_vials:
            if filters.queue_type != "Vial":
                raise HTTPException(422, "Choose a Vial queue to run plate samples as vials.")
            narrowed = narrowed.with_plate_samples_as_vials()
        if filters.queue_type == "Vial":
            rows = narrowed.vial_samples().table
        else:
            plates = {self.containers[0]: frozenset(filters.plate_ids)} if filters.plate_ids else {}
            rows = narrowed.plate_samples(plate_ids=plates).table
        return rows, narrowed.placement


def _check_samples(rows: pl.DataFrame, admitted: pl.DataFrame, mode: QueueMode) -> None:
    keys = ["container_id", "sample_id"]
    if mode == "Plate":
        keys.extend(["plate_id", "grid_position"])
    if not rows.select(keys).join(admitted.select(keys), on=keys, how="anti").is_empty():
        raise HTTPException(403, "The queue contains samples outside the selected orders.")
    if rows.select(keys).is_duplicated().any():
        raise HTTPException(422, "A sample may only appear once in the same vial or well.")


def _order_routes(
    service: QueueService,
    session: Callable[..., AppSession],
    selections: State[OrderSelection],
    all_projects: bool,
    container_type: bool,
) -> APIRouter:
    router = APIRouter()

    def cache(current: AppSession) -> ContainerCache:
        return ContainerCache(current.client, active_only=not all_projects)

    @router.get("/api/bootstrap")
    def bootstrap(current: Annotated[AppSession, Depends(session)]):
        launch_id = _launch_id(current)
        launch = (
            cache(current).fetch_container_row(launch_id, with_type=container_type) if launch_id is not None else None
        )
        launch_row = launch.to_dicts()[0] if launch is not None and not launch.is_empty() else None
        return {
            **service.bootstrap(),
            "mode": "portal",
            "user": current.client.auth.login,
            "instance": current.instance_slug,
            "employee": current.is_employee,
            "launch_id": launch_id,
            "launch_order": launch_row,
            "sources": [source.value for source in SampleSource],
        }

    @router.get("/api/orders")
    def orders(current: Annotated[AppSession, Depends(session)]):
        _require_employee(current)
        return cache(current).read_containers(with_type=container_type).to_dicts()

    @router.post("/api/orders/refresh")
    def refresh(current: Annotated[AppSession, Depends(session)]):
        _require_employee(current)
        container_cache = cache(current)
        if container_type:
            container_cache.write_containers_with_plates()
        else:
            container_cache.write_containers()
        return container_cache.read_containers(with_type=container_type).to_dicts()

    @router.post("/api/orders/select")
    def select(source: OrderSource, request: Request, current: Annotated[AppSession, Depends(session)]):
        ids = tuple(dict.fromkeys(source.container_ids))
        if not current.is_employee and ids != (_launch_id(current),):
            raise HTTPException(403, "Select the order from which qg was launched.")
        selected = current.bfabric.load_sample_selection(list(ids), source=source.source)
        selection_id = selections.add(_owner(current, request), OrderSelection(ids, selected))
        plates = selected.plates.get(ids[0], {})
        placement = selected.composition
        available = (("Vial", placement.has_vials), ("Plate", placement.has_plates))
        return {
            "id": selection_id,
            "modes": [mode for mode, supported in available if supported],
            "generations": [
                {"id": group, "label": generation_label(group, size)}
                for group, size in selected.generation_counts.items()
            ],
            "plates": sorted(plate.id for plate in plates.values()),
            "fallback_ids": selected.fallback_container_ids,
        }

    @router.post("/api/orders/samples")
    def samples(filters: SampleFilter, request: Request, current: Annotated[AppSession, Depends(session)]):
        selected = selections.get(_owner(current, request), filters.selection_id)
        rows, placement = selected.samples(filters)
        origins = []
        available = selected.selection.restricted_to_generations(filters.generations)
        vials_after_conversion = (
            rows.height
            if filters.plates_as_vials
            else available.with_plate_samples_as_vials().vial_samples().table.height
        )
        if filters.plates_as_vials:
            plate_rows = available.plate_samples(plate_ids={}).table
            origins = plate_rows.select("container_id", "sample_id", "plate_id", "grid_position").to_dicts()
        return {
            "rows": rows.to_dicts(),
            "placement": placement._asdict(),
            "plate_origins": origins,
            "vials_after_conversion": vials_after_conversion,
        }

    return router


def _upload_workunit(run_id: str, run: Run, target: UploadTarget, current: AppSession) -> dict:
    with run.lock:
        if target.container_id not in run.uploaded:
            workunit = gather_workunit_parameters(
                run.input,
                app_version=__version__,
                application_id=current.application_id,
                target_container_id=target.container_id,
                queue_output_filename=run.filename,
                queue_output_str=run.content,
            )
            try:
                run.uploaded[target.container_id] = current.feeder_uploader.upload(workunit)
            except Exception as exc:
                logger.error("Workunit upload failed for run {} ({})", run_id, type(exc).__name__)
                raise HTTPException(
                    502,
                    "B-Fabric did not confirm the upload. Check the target order for a workunit before retrying.",
                ) from exc
            run.audit(run_id)
        message = run.uploaded[target.container_id]
    link = re.fullmatch(r"Created \[(Workunit \d+)\]\((https?://[^\s]+)\)", message)
    return {
        "message": f"Created {link[1]}" if link else message.replace("**", ""),
        "url": link[2] if link else None,
    }


def portal_app(
    config_dir: Path | None = None,
    *,
    all_projects: bool = False,
    container_type: bool = False,
    authenticate: bool = True,
    allow_unauthenticated: bool = False,
    mount_path: str = "/queue-gen",
) -> FastAPI:
    app = web_app()
    service = QueueService(config_dir)
    selections = State[OrderSelection](limit=32, lifetime=3600)

    def session(request: Request) -> AppSession:
        return session_for(request, allow_unauthenticated=allow_unauthenticated)

    def queue_access(request: Request, current: Annotated[AppSession, Depends(session)]) -> QueueAccess:
        return QueueAccess(_owner(current, request), portal=True)

    app.include_router(queue_routes(service, queue_access))
    if authenticate:
        apply_bfabric_auth(app, app_name="queue-gen", mount_path=mount_path)

    app.include_router(_order_routes(service, session, selections, all_projects, container_type))

    @app.post("/api/queue/runs")
    def generate(draft: PortalQueueDraft, request: Request, current: Annotated[AppSession, Depends(session)]):
        owner = _owner(current, request)
        source = selections.get(owner, draft.selection_id)
        mode = draft.combination.queue_type
        rows = draft.sample_frame()
        admitted, _ = source.samples(
            SampleFilter(
                selection_id=draft.selection_id,
                queue_type=mode,
                generations=list(source.selection.generation_counts),
                plate_ids=[],
                plates_as_vials=draft.plates_as_vials,
            )
        )
        _check_samples(rows, admitted, mode)
        user = draft.user if current.is_employee else current.client.auth.login
        return service.build(
            draft, rows, owner=owner, containers=source.containers, user=user, provenance=current.base_url
        )

    @app.post("/api/queue/runs/{run_id}/upload")
    def upload(run_id: str, target: UploadTarget, request: Request, current: Annotated[AppSession, Depends(session)]):
        run = service.runs.get(_owner(current, request), run_id)
        if target.container_id not in run.containers:
            raise HTTPException(403, "The upload target must be one of the selected orders.")
        return _upload_workunit(run_id, run, target, current)

    return app
