"""Queue form options, generation and saved preview endpoints."""

import datetime
import json
import math
import os
from collections.abc import Callable
from dataclasses import dataclass, field
from pathlib import Path
from threading import Lock
from typing import Annotated, Literal

import polars as pl
from fastapi import APIRouter, Depends, FastAPI, HTTPException, UploadFile
from fastapi.encoders import jsonable_encoder
from pydantic import BaseModel, Field, TypeAdapter, ValidationError

from qg import __version__
from qg.apps import queue_app_shared as shared
from qg.apps.integrations.example_params import list_example_params, read_example_params
from qg.apps.integrations.example_samples import list_example_sample_tables, read_example_sample_table
from qg.apps.integrations.local_samples import IncompletePlateTable, parse_sample_table
from qg.config_models.loader import ConfigValidationError, QGConfiguration, qg_configuration
from qg.params_models import PositionedQueueInput, QueueInput, QueueParameters, parse_queue_input, sanitize_path_segment
from qg.sample_rows import PlateSampleRow, PlateSampleTable, VialSampleRow, VialSampleTable
from qg.viz.balance import plate_balance, queue_balance
from qg.viz.plate import build_plate_figure, build_plate_wells
from qg.viz.timeline import build_timeline_figure
from qg.web.server import attachment, uploaded_bytes, web_app
from qg.web.state import Owner, State

QueueMode = Literal["Vial", "Plate"]
_SAMPLES = 10_000
_VIAL_ROWS = TypeAdapter(list[VialSampleRow])
_PLATE_ROWS = TypeAdapter(list[PlateSampleRow])
_LOCAL: Owner = ("local",)


class Combination(BaseModel):
    tech_area: str
    queue_type: QueueMode
    sampler: str
    instrument: str
    plate_layout: str
    qc_layout_name: str
    pattern_name: str

    def matching_rows(self, config: QGConfiguration) -> pl.DataFrame:
        matching = config.to_overview_table().filter(**self.model_dump())
        if matching.is_empty():
            raise HTTPException(422, "Choose a valid instrument, sampler, layout and pattern combination.")
        return matching


class QueueDraft(BaseModel):
    combination: Combination
    date: datetime.date
    user: str
    queue_name: str = ""
    polarity: list[Literal["pos", "neg"]]
    method: dict[Literal["pos", "neg"], str]
    randomization: Literal["no", "random", "blocked", "blocked_uniform"]
    seed: int | None = Field(default=None, ge=0, le=2**32 - 1, strict=True)
    inj_vol: str = ""
    qc_frequency: str = ""
    start_tray: str = ""
    start_position: str = "A1"
    level_concentrations: dict[int, str] = Field(default_factory=dict)
    rows: list[dict] = Field(min_length=1, max_length=_SAMPLES)
    selection_id: str = ""

    def sample_frame(self) -> pl.DataFrame:
        try:
            if self.combination.queue_type == "Plate":
                return PlateSampleTable.from_rows(_PLATE_ROWS.validate_python(self.rows)).table
            return VialSampleTable.from_rows(_VIAL_ROWS.validate_python(self.rows)).table
        except ValidationError as exc:
            error = exc.errors(include_input=False)[0]
            raise HTTPException(
                422, f"Sample row {int(error['loc'][0]) + 1}, {error['loc'][-1]}: {error['msg']}"
            ) from exc

    def parameters(self, config: QGConfiguration, user: str) -> QueueParameters:
        combo = self.combination
        matching = combo.matching_rows(config)
        try:
            params, error = shared.build_queue_parameters(
                tech_area=combo.tech_area,
                instrument=combo.instrument,
                sampler=combo.sampler,
                output_format=matching["output_format"][0],
                queue_pattern=combo.pattern_name,
                queue_type=combo.queue_type,
                plate_layout=combo.plate_layout,
                qc_layout_name=combo.qc_layout_name,
                polarity_flags=dict.fromkeys(self.polarity, True),
                date=self.date,
                user=user,
                queue_name=self.queue_name,
                method_pos=self.method.get("pos") if "pos" in self.polarity else None,
                method_neg=self.method.get("neg") if "neg" in self.polarity else None,
                randomization=self.randomization,
                seed=self.seed,
                inj_vol_text=self.inj_vol,
                qc_frequency_text="" if combo.qc_layout_name == "no_layout" else self.qc_frequency,
                start_position=self.start_position,
                start_tray=self.start_tray,
                level_concentrations=self.level_concentrations,
            )
        except ValueError as exc:
            raise HTTPException(422, str(exc)) from exc
        if params is None:
            raise HTTPException(422, error.errors(include_input=False)[0]["msg"] if error else "Invalid parameters.")
        return params


@dataclass(frozen=True)
class QueueAccess:
    owner: Owner
    portal: bool = False


@dataclass
class Run:
    input: QueueInput
    positioned: PositionedQueueInput
    config: QGConfiguration
    raw: pl.DataFrame
    formatted: pl.DataFrame
    content: str
    filename: str
    params_name: str
    containers: tuple[int, ...]
    uploaded: dict[int, str] = field(default_factory=dict)
    lock: Lock = field(default_factory=Lock)
    audited: bool = False

    def audit(self, run_id: str) -> None:
        if not self.audited:
            params = self.input.parameters
            segments = (params.tech_area, params.instrument, params.sampler)
            label = "_".join(sanitize_path_segment(value) for value in segments)
            shared.commit_run_artifacts(self.input, self.positioned, self.raw, stem=f"{label}_{run_id}")
            self.audited = True

    def describe(self, run_id: str) -> dict:
        return {
            "id": run_id,
            "filename": self.filename,
            "params_name": self.params_name,
            "parameters": self.input.parameters,
            "qg_version": self.input.qg_version,
            "raw": self.raw.to_dicts(),
            "formatted": self.formatted.to_dicts(),
            "container_ids": self.containers,
        }

    def download(self):
        media_type = "application/xml" if self.filename.endswith(".xml") else "text/csv"
        return attachment(self.content, self.filename, media_type)

    def chart(self, kind: str, color: str, cell: int, tray: str = "") -> dict:
        if kind == "timeline":
            figure = build_timeline_figure(self.raw, color_by="qc_cadence" if color == "qc" else "grouping_var")
            score = queue_balance(self.raw)
        else:
            geometry = self.raw.filter((pl.col("row") != "") & (pl.col("col") != 0))
            if tray:
                geometry = geometry.filter(pl.col("tray").cast(pl.String) == tray)
            if geometry.is_empty():
                return {"message": "Plate view is unavailable for a layout without row and column positions."}
            layout = self.config.plate_layouts.get_layout(self.input.parameters.plate_layout)
            orders = sorted(geometry["container_id"].unique().to_list())
            wells = build_plate_wells(geometry)
            has_groups = geometry["grouping_var"].null_count() < geometry.height
            color_by = "grouping_var" if color == "group" and has_groups else "category"
            figure = build_plate_figure(wells, layout, orders, cell=cell, color_by=color_by)
            score = plate_balance(self.raw)
        encoded = figure.to_json()
        assert encoded is not None
        return {"figure": json.loads(encoded), "score": score}

    def qc_positions(self) -> list[dict]:
        params = self.input.parameters
        table = shared.resolve_qc_layout_preview(
            self.config,
            tech_area=params.tech_area,
            sampler=params.sampler,
            plate_layout=params.plate_layout,
            qc_layout=params.qc_layout_name,
            pattern=params.queue_pattern,
            raw_queue_df=self.raw,
        )
        return table.to_dicts() if table is not None else []


class QueueService:
    """Own loading the queue configuration and turning inputs into accessible runs."""

    def __init__(self, config_dir: Path | None) -> None:
        self._config_dir = config_dir
        self.runs = State[Run](limit=32, lifetime=3600)

    @property
    def config(self) -> QGConfiguration:
        return qg_configuration(self._config_dir) if self._config_dir is not None else qg_configuration()

    def bootstrap(self) -> dict:
        config = self.config
        combinations = config.to_overview_table().drop_nulls().to_dicts()
        defaults = config.tech_area_defaults
        return {
            "version": __version__,
            "combinations": combinations,
            "technology": {
                tech: {
                    "polarities": defaults.get_default_polarities(tech),
                    "user": defaults.get_default_user(tech),
                    "areas": defaults.get_bfabric_areas(tech),
                    "suffixes": shared.suffix_options_for_tech(config, tech),
                }
                for tech in sorted({row["tech_area"] for row in combinations})
            },
        }

    def options(self, combo: Combination) -> dict:
        config = self.config
        combo.matching_rows(config)
        tech, instrument, pattern = combo.tech_area, combo.instrument, combo.pattern_name
        sampler = config.samplers.get_sampler(combo.sampler)
        layout = config.plate_layouts.get_layout(combo.plate_layout)
        methods = shared.load_methods_table(config, tech, instrument)
        pos, neg = shared.available_method_names(config, methods, tech, instrument, pattern)
        qc = shared.resolve_qc_layout_preview(
            config,
            tech_area=tech,
            sampler=combo.sampler,
            plate_layout=combo.plate_layout,
            qc_layout=combo.qc_layout_name,
            pattern=pattern,
            raw_queue_df=None,
        )
        sample_ids = config.qc_layouts_well.get_sample_ids(tech, combo.qc_layout_name, combo.plate_layout)
        levels = {
            sample.level
            for sid in sample_ids
            if (sample := config.samples.get_sample(tech, sid)).sample_type == "Std Bracket"
            and sample.level is not None
        }
        return {
            "trays": [str(tray) for tray in sampler.trays],
            "wells": [f"{row}{col}" for row in layout.rows for col in layout.cols],
            "methods": {"pos": pos, "neg": neg},
            "qc_frequency": shared.resolve_default_qc_frequency(config, tech, pattern),
            "sample_volume": config.samples.get_sample(tech, config.samples.DEFAULT_SAMPLE_ID).inj_vol,
            "qc_positions": qc.to_dicts() if qc is not None else [],
            "levels": sorted(levels),
        }

    def build(
        self,
        draft: QueueDraft,
        rows: pl.DataFrame,
        *,
        owner: Owner,
        containers: tuple[int, ...],
        user: str,
        provenance: str | None,
    ) -> dict:
        config = self.config
        params = draft.parameters(config, user)
        try:
            queue_input, error = shared.build_queue_input(
                config,
                params,
                rows,
                has_samples_source=True,
                provenance_instance=provenance,
            )
        except (KeyError, ConfigValidationError) as exc:
            raise HTTPException(422, str(exc)) from exc
        if queue_input is None:
            raise HTTPException(422, error or "Select at least one sample.")
        return self.generate(
            owner,
            config,
            queue_input,
            containers,
            shared.params_json_filename(queue_input.parameters, rows),
        )

    def generate(
        self,
        owner: Owner,
        config: QGConfiguration,
        queue_input: QueueInput,
        containers: tuple[int, ...],
        params_name: str,
    ) -> dict:
        params = queue_input.parameters
        volume = params.inj_vol_override
        if volume is not None and (volume <= 0 or not math.isfinite(volume)):
            raise HTTPException(422, "Sample volume must be a positive finite number.")
        if params.qc_frequency_override is not None and params.qc_frequency_override <= 0:
            raise HTTPException(422, "QC frequency must be a positive whole number.")
        if not params.polarity:
            raise HTTPException(422, "Select at least one polarity.")
        try:
            result = shared.generate_queue(config, queue_input, params)
        except (KeyError, ConfigValidationError, pl.exceptions.PolarsError) as exc:
            raise HTTPException(422, str(exc)) from exc
        if result.error:
            raise HTTPException(422, result.error)
        assert result.positioned_input is not None and result.raw_df is not None
        assert result.generated_df is not None and result.output_str is not None
        if result.raw_df.is_empty() or result.generated_df.is_empty():
            raise HTTPException(422, "The queue contains no injections.")
        filename = shared.queue_output_filename(params, list(containers), result.file_extension)
        assert filename is not None
        run = Run(
            queue_input,
            result.positioned_input,
            config,
            result.raw_df,
            result.generated_df,
            result.output_str,
            Path(filename.replace("\\", "/")).name,
            Path(params_name.replace("\\", "/")).name,
            containers,
        )
        run_id = self.runs.add(owner, run)
        return run.describe(run_id)


def queue_routes(service: QueueService, access: Callable[..., QueueAccess]) -> APIRouter:
    router = APIRouter(prefix="/api/queue")

    @router.post("/options")
    def options(combo: Combination, _access: Annotated[QueueAccess, Depends(access)]):
        return service.options(combo)

    @router.get("/runs/{run_id}/parameters")
    def parameters(run_id: str, actor: Annotated[QueueAccess, Depends(access)]):
        run = service.runs.get(actor.owner, run_id)
        return attachment(run.input.model_dump_json(indent=2), run.params_name, "application/json")

    @router.get("/runs/{run_id}/download")
    def download(run_id: str, actor: Annotated[QueueAccess, Depends(access)]):
        run = service.runs.get(actor.owner, run_id)
        with run.lock:
            if actor.portal and not run.uploaded:
                raise HTTPException(409, "Upload this queue to B-Fabric before downloading.")
            run.audit(run_id)
        return run.download()

    @router.get("/runs/{run_id}/qc-positions")
    def qc_positions(run_id: str, actor: Annotated[QueueAccess, Depends(access)]):
        return service.runs.get(actor.owner, run_id).qc_positions()

    @router.get("/runs/{run_id}/chart")
    def chart(
        run_id: str,
        actor: Annotated[QueueAccess, Depends(access)],
        kind: Literal["plate", "timeline"],
        color: Literal["type", "group", "qc"],
        cell: Annotated[int, Field(ge=14, le=52)] = 30,
        tray: str = "",
    ):
        return service.runs.get(actor.owner, run_id).chart(kind, color, cell, tray)

    return router


def _local_access() -> QueueAccess:
    return QueueAccess(_LOCAL)


def _parsed(data: bytes, name: str, *, as_vials: bool = False) -> dict:
    try:
        table = parse_sample_table(data, name, as_vials=as_vials)
    except IncompletePlateTable as exc:
        raise HTTPException(422, {"code": "incomplete_plate", "message": str(exc)}) from exc
    except ValueError as exc:
        raise HTTPException(422, str(exc)) from exc
    if table.df.height > _SAMPLES:
        raise HTTPException(413, f"Sample tables are limited to {_SAMPLES} rows.")
    return {"mode": table.mode.capitalize(), "rows": table.df.to_dicts(), "filename": name}


def _replay(service: QueueService, queue_input: QueueInput, filename: str) -> dict:
    try:
        config = queue_input.resolved_config.to_configuration()
    except (ValueError, KeyError, ConfigValidationError) as exc:
        raise HTTPException(422, str(exc)) from exc
    return service.generate(_LOCAL, config, queue_input, tuple(sorted(queue_input.queue.batches)), filename)


def local_app(config_dir: Path | None = None) -> FastAPI:
    service = QueueService(config_dir)
    app = web_app()
    app.include_router(queue_routes(service, _local_access))

    @app.get("/api/bootstrap")
    def bootstrap():
        return {
            **service.bootstrap(),
            "mode": "local",
            "user": os.environ.get("USER", ""),
            "sample_examples": jsonable_encoder(list_example_sample_tables()),
            "params_examples": jsonable_encoder(list_example_params()),
        }

    @app.post("/api/samples/upload")
    def upload(file: UploadFile, as_vials: bool = False):
        return _parsed(uploaded_bytes(file), file.filename or "samples.csv", as_vials=as_vials)

    @app.get("/api/samples/examples/{example_id}")
    def example(example_id: str, download: bool = False):
        try:
            entry, content = read_example_sample_table(example_id)
        except KeyError as exc:
            raise HTTPException(404, "Unknown sample example.") from exc
        if download:
            return attachment(content, entry.filename, "application/octet-stream")
        return _parsed(content, entry.filename)

    @app.post("/api/queue/runs")
    def generate(draft: QueueDraft):
        rows = draft.sample_frame()
        containers = tuple(rows["container_id"].unique().sort().to_list())
        return service.build(draft, rows, owner=_LOCAL, containers=containers, user=draft.user, provenance=None)

    @app.post("/api/queue/replay")
    def upload_params(file: UploadFile):
        return _replay(service, _parse_replay(file), file.filename or "parameters.json")

    @app.post("/api/queue/replay/{example_id}")
    def example_params(example_id: str):
        try:
            entry, queue_input = read_example_params(example_id)
        except KeyError as exc:
            raise HTTPException(404, "Unknown Parameters JSON example.") from exc
        return _replay(service, queue_input, entry.filename)

    return app


def _parse_replay(file: UploadFile) -> QueueInput:
    try:
        return parse_queue_input(uploaded_bytes(file))
    except ValueError as exc:
        raise HTTPException(
            422, "Invalid Parameters JSON. A complete qg run with embedded configuration is required."
        ) from exc
