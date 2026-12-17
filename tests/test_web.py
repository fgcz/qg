"""HTTP contracts shared by the packaged GUI and the qg CLI."""

import json
from pathlib import Path

import pytest
from fastapi import FastAPI
from fastapi.testclient import TestClient

from qg.config_models.loader import _DEFAULT_CONFIG_DIR
from qg.generator import QueueGenerator, format_table, write_queue
from qg.params_models import parse_queue_input
from qg.web.editor import editor_app
from qg.web.queue import local_app

HEADERS = {"X-QG-Request": "1"}


@pytest.fixture
def local(tmp_path, monkeypatch):
    monkeypatch.setattr("qg.artifacts.ARTIFACTS_DIR", tmp_path)
    return TestClient(local_app(), headers=HEADERS)


def choose_combo(bootstrap, **filters):
    rows = bootstrap["combinations"]
    return next(row for row in rows if all(row[key] == value for key, value in filters.items()))


def queue_draft(combination, rows, **overrides):
    return {
        "combination": combination,
        "date": "2026-05-20",
        "user": "analytic",
        "queue_name": "goldenref",
        "polarity": ["pos"],
        "method": {},
        "randomization": "no",
        "inj_vol": "1",
        "rows": rows,
        **overrides,
    }


def download_path(run, name):
    return f"/api/queue/runs/{run['id']}/{name}"


@pytest.mark.parametrize(
    ("technology", "sampler", "instrument", "format_name", "suffix", "polarities"),
    [
        ("Proteomics", "Vanquish", "ASTRAL_1", "xcalibur_sii", ".csv", ["pos"]),
        ("Proteomics", "Evosep", "ASTRAL_1", "chronos", ".csv", ["pos"]),
        ("Proteomics", "Evosep", "TIMSTOF_1", "hystar", ".xml", ["pos"]),
        ("Metabolomics", "Vanquish", "EXPLORIS_3", "xcalibur_sii", ".csv", ["pos", "neg"]),
    ],
)
def test_download_matches_cli_engine(local, technology, sampler, instrument, format_name, suffix, polarities):
    boot = local.get("/api/bootstrap").json()
    combo = next(
        row
        for row in boot["combinations"]
        if (row["tech_area"], row["sampler"], row["instrument"], row["queue_type"])
        == (technology, sampler, instrument, "Vial")
        and row["pattern_name"] == row["default_pattern"]
    )
    rows = local.get("/api/samples/examples/vial_5x5").json()["rows"]
    response = local.post("/api/queue/runs", json=queue_draft(combo, rows, polarity=polarities))
    assert response.status_code == 200, response.text
    run = response.json()
    params = local.get(download_path(run, "parameters"))
    saved = parse_queue_input(params.content)
    generator = QueueGenerator(saved.resolved_config.to_configuration(), saved.position_queue())
    generated = generator.build_rows()
    expected = format_table(generated, generator.output_format, generator.plate_layout, generator.tech_area)

    assert saved.parameters.seed == run["parameters"]["seed"]
    assert saved.parameters.output_format == format_name
    assert run["filename"].endswith(suffix)
    content = write_queue(expected, generator.output_format)
    assert run["formatted"] == expected.to_dicts()
    assert local.get(download_path(run, "download")).content == content.encode()


def test_xlsx_matches_csv_through_the_upload_route(local):
    examples = Path(__file__).parent.parent / "src" / "qg" / "examples" / "sample_tables"
    with (examples / "vial_samples_5x5.xlsx").open("rb") as file:
        xlsx = local.post("/api/samples/upload", files={"file": ("test.xlsx", file)})
    csv = local.get("/api/samples/examples/vial_5x5")

    assert xlsx.status_code == 200
    assert xlsx.json()["mode"] == "Vial"
    assert xlsx.json()["rows"] == csv.json()["rows"]


def test_invalid_sample_file_has_an_actionable_error(local):
    response = local.post("/api/samples/upload", files={"file": ("test.csv", b"sample_id,sample_name\n1,test\n")})
    assert response.status_code == 422
    assert "container_id" in response.json()["detail"]


def test_replay_uses_saved_configuration_and_seed(local):
    run = local.post("/api/queue/replay/repro_proteomics_12", json={}).json()
    saved = parse_queue_input(local.get(download_path(run, "parameters")).content)
    saved.resolved_config.output_format.columns["Config source"] = "literal:embedded"
    response = local.post("/api/queue/replay", files={"file": ("saved.json", saved.model_dump_json())})
    assert response.status_code == 200, response.text
    assert response.json()["parameters"]["seed"] == saved.parameters.seed
    assert response.json()["formatted"][0]["Config source"] == "embedded"


def test_mounted_app_serves_relative_assets_and_bootstrap():
    app = FastAPI()
    app.mount("/queue-gen", local_app())
    app.mount("/queue-gen-editor", editor_app())
    client = TestClient(app)

    for prefix in ("queue-gen", "queue-gen-editor"):
        index = client.get(f"/{prefix}/")
        assert index.status_code == 200
        assert "./assets/" in index.text
        asset = index.text.split('src="./assets/', 1)[1].split('"', 1)[0]
        assert client.get(f"/{prefix}/assets/{asset}").status_code == 200
        assert client.get(f"/{prefix}/api/bootstrap").status_code == 200


def test_editor_preview_validates_and_never_saves():
    client = TestClient(editor_app(_DEFAULT_CONFIG_DIR), headers=HEADERS)
    draft = client.get("/api/bootstrap").json()
    validated = client.post("/api/editor/validate", json=draft)
    assert validated.status_code == 200
    assert validated.json()["message"] == "Configuration is valid."
    assert validated.json()["projection"] == draft["projection"]
    assert client.post("/api/editor/save", json=draft).status_code == 404
    assert client.post("/api/editor/review", json=draft).status_code == 404


def test_state_changing_routes_require_the_browser_header():
    client = TestClient(local_app())
    assert client.post("/api/queue/replay/repro_proteomics_12", json={}).status_code == 403


def test_options_offer_calibration_levels_only_for_calibration_layout(local):
    boot = local.get("/api/bootstrap").json()
    calibration = next(row for row in boot["combinations"] if row["qc_layout_name"] == "cal_series")
    empty = next(row for row in boot["combinations"] if row["qc_layout_name"] == "no_layout")

    assert local.post("/api/queue/options", json=calibration).json()["levels"]
    options = local.post("/api/queue/options", json=empty).json()
    assert options["levels"] == []
    assert options["qc_positions"] == []


@pytest.mark.parametrize(
    "override, field",
    [
        ({"inj_vol": "-1"}, "volume"),
        ({"inj_vol": "0"}, "volume"),
        ({"inj_vol": "inf"}, "volume"),
        ({"qc_frequency": "0"}, "QC frequency"),
        ({"qc_frequency": "-1"}, "QC frequency"),
        ({"qc_frequency": "1.5"}, "QC frequency"),
        ({"polarity": []}, "polarity"),
    ],
)
def test_invalid_queue_overrides_are_rejected(local, override, field):
    boot = local.get("/api/bootstrap").json()
    combo = next(
        row for row in boot["combinations"] if row["queue_type"] == "Vial" and row["qc_layout_name"] != "no_layout"
    )
    rows = local.get("/api/samples/examples/vial_5x5").json()["rows"]
    response = local.post("/api/queue/runs", json=queue_draft(combo, rows, **override))
    assert response.status_code == 422
    assert field in response.json()["detail"]


def test_plate_import_requires_explicit_vial_fallback(local):
    file = ("partial.csv", b"sample_id,sample_name,container_id,plate_id\n1,test,10,1\n")
    response = local.post("/api/samples/upload", files={"file": file})
    assert response.status_code == 422
    assert response.json()["detail"]["code"] == "incomplete_plate"
    assert "grid_position" in response.json()["detail"]["message"]
    response = local.post("/api/samples/upload?as_vials=true", files={"file": file})
    assert response.status_code == 200
    assert response.json()["mode"] == "Vial"
    assert "plate_id" not in response.json()["rows"][0]


def test_plate_queue_reserves_explicit_trays_before_automatic_assignment(local):
    boot = local.get("/api/bootstrap").json()
    combo = choose_combo(
        boot,
        tech_area="Proteomics",
        sampler="Vanquish",
        instrument="ASTRAL_1",
        queue_type="Plate",
        qc_layout_name="standard",
        pattern_name="standard",
    )
    table = (
        b"sample_id,sample_name,container_id,plate_id,grid_position,tray\n"
        b'1,Auto,10,1,A1,""\n2,Fixed,10,2,A1,R\n3,Same plate,10,2,A2,"  "\n'
    )
    response = local.post("/api/samples/upload", files={"file": ("test.csv", table)})
    assert response.status_code == 200, response.text
    rows = response.json()["rows"]
    assert [row["tray"] for row in rows] == [None, "R", None]
    response = local.post("/api/queue/runs", json=queue_draft(combo, rows, start_tray="R"))
    assert response.status_code == 200, response.text
    positions = {row["Sample Name"]: row["Position"] for row in response.json()["formatted"]}
    assert positions["Auto"] != "R:A1"
    assert positions["Auto"].endswith(":A1")
    assert positions["Fixed"] == "R:A1"
    assert positions["Same plate"] == "R:A2"


@pytest.mark.parametrize(
    "second_plate,second_tray,error",
    [
        (1, "R", "conflicting trays"),
        (2, "Y", "already assigned"),
        (2, "not-a-tray", "unavailable"),
    ],
)
def test_plate_queue_rejects_conflicting_or_unavailable_explicit_trays(local, second_plate, second_tray, error):
    combo = choose_combo(
        local.get("/api/bootstrap").json(),
        tech_area="Proteomics",
        sampler="Vanquish",
        instrument="ASTRAL_1",
        queue_type="Plate",
        qc_layout_name="standard",
        pattern_name="standard",
    )
    first = {
        "sample_id": 1,
        "sample_name": "First",
        "container_id": 10,
        "plate_id": 1,
        "grid_position": "A1",
        "tray": "Y",
    }
    second = {
        **first,
        "sample_id": 2,
        "sample_name": "Second",
        "plate_id": second_plate,
        "tray": second_tray,
        "grid_position": "A2",
    }
    response = local.post("/api/queue/runs", json=queue_draft(combo, [first, second]))
    assert response.status_code == 422
    assert error in response.json()["detail"]


def test_replay_rejects_an_invalid_override_before_generation(local):
    run = local.post("/api/queue/replay/repro_proteomics_12", json={}).json()
    saved = local.get(download_path(run, "parameters")).json()
    saved["parameters"]["qc_frequency_override"] = 0
    response = local.post("/api/queue/replay", files={"file": ("saved.json", json.dumps(saved))})
    assert response.status_code == 422
    assert "QC frequency" in response.json()["detail"]


def test_draft_seed_keeps_automatic_name_and_randomized_order(local):
    combo = choose_combo(
        local.get("/api/bootstrap").json(),
        tech_area="Proteomics",
        instrument="ASTRAL_1",
        sampler="Vanquish",
        queue_type="Vial",
        qc_layout_name="standard",
        pattern_name="standard",
    )
    rows = local.get("/api/samples/examples/vial_5x5").json()["rows"]
    draft = queue_draft(combo, rows, queue_name="", seed=0, randomization="random")
    first = local.post("/api/queue/runs", json=draft).json()
    second = local.post("/api/queue/runs", json={**draft, "inj_vol": "2.5"}).json()
    changed = local.post("/api/queue/runs", json={**draft, "seed": 765}).json()

    def injection_order(run):
        return [row["sample_id"] for row in run["raw"] if row["slot_kind"] == "user"]

    assert first["parameters"]["queue_name"] == second["parameters"]["queue_name"] == "00000000"
    assert injection_order(first) == injection_order(second)
    assert injection_order(first) != injection_order(changed)
    saved = local.get(download_path(changed, "parameters")).content
    replay = local.post("/api/queue/replay", files={"file": ("run.json", saved)}).json()
    assert changed["raw"] == replay["raw"]
    assert local.post("/api/queue/runs", json={**draft, "seed": 2**32}).status_code == 422


def test_editor_validation_reports_submitted_rows_and_toml_locations():
    client = TestClient(editor_app(), headers=HEADERS)
    draft = client.get("/api/bootstrap").json()
    draft["tables"]["samples"][1]["inj_vol"] = -1
    draft["toml"]["queue_patterns"] = "# Heading\n[broken"
    invalid = client.post("/api/editor/validate", json=draft)
    assert invalid.status_code == 422
    issues = invalid.json()["issues"]
    assert any(issue["section"] == "samples" and issue["row"] == 1 and issue["field"] == "inj_vol" for issue in issues)
    assert any(issue["section"] == "queue_patterns" and issue["line"] == 2 and issue["column"] > 0 for issue in issues)
