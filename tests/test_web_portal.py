"""Exercise authorized sample loading, the feeder boundary and editor writes."""

from base64 import b64decode
from dataclasses import replace
from pathlib import Path
from shutil import copytree
from unittest.mock import Mock

import pytest
from fastapi.testclient import TestClient

pytest.importorskip("bfabric")

from qg.bfabric_utils import SessionError  # noqa: E402
from qg.config_models.loader import _DEFAULT_CONFIG_DIR  # noqa: E402
from qg.web.editor import editor_app  # noqa: E402
from qg.web.portal import portal_app  # noqa: E402
from tests.gui._fake_bfabric import build_test_session  # noqa: E402
from tests.test_web import HEADERS, choose_combo, download_path, queue_draft  # noqa: E402

pytestmark = pytest.mark.bfabric
FIXTURES = Path(__file__).parent / "gui" / "fixtures"


@pytest.fixture
def sessions(monkeypatch, tmp_path):
    monkeypatch.setattr("qg.artifacts.ARTIFACTS_DIR", tmp_path / "audit")
    employee = build_test_session(FIXTURES / "bfabric", is_employee=True)
    pinned = build_test_session(FIXTURES / "bfabric", is_employee=False, entity_id=37180)

    def session(request):
        if request.headers.get("test-actor") == "anonymous":
            raise SessionError("Authentication required.")
        return pinned if request.headers.get("test-actor") == "pinned" else employee

    monkeypatch.setattr("qg.bfabric_utils._TEST_SESSION_FACTORY", session)
    return employee


@pytest.fixture
def portal(sessions):
    return TestClient(portal_app(authenticate=False), headers=HEADERS)


def admitted_rows(portal, ids, *, kind="Plate", source="Order items", headers=None):
    selection = portal.post("/api/orders/select", json={"container_ids": ids, "source": source}, headers=headers).json()
    response = portal.post(
        "/api/orders/samples",
        json={
            "selection_id": selection["id"],
            "queue_type": kind,
            "generations": [item["id"] for item in selection["generations"]],
            "plate_ids": [],
        },
        headers=headers,
    )
    assert response.status_code == 200, response.text
    return selection, response.json()["rows"]


def plate_draft(portal, ids, headers=None):
    source, rows = admitted_rows(portal, ids, headers=headers)
    combo = choose_combo(
        portal.get("/api/bootstrap", headers=headers).json(),
        tech_area="Proteomics",
        instrument="ASTRAL_1",
        sampler="Vanquish",
        queue_type="Plate",
        plate_layout="Plate_96",
        pattern_name="standard",
        qc_layout_name="standard",
    )
    return queue_draft(combo, rows, selection_id=source["id"], method={"pos": "DIA_60min"})


def test_upload_reuses_the_preview_and_golden_output(portal, sessions, monkeypatch):
    uploader = Mock(wraps=sessions.feeder_uploader)
    monkeypatch.setattr("qg.bfabric_utils._TEST_SESSION_FACTORY", lambda _: replace(sessions, feeder_uploader=uploader))
    draft = plate_draft(portal, [37180])
    draft["method"]["pos"] = portal.post("/api/queue/options", json=draft["combination"]).json()["methods"]["pos"][0]
    answer = portal.post("/api/queue/runs", json=draft)
    assert answer.status_code == 200, answer.text
    run = answer.json()
    assert portal.get(download_path(run, "download")).status_code == 409

    path = download_path(run, "upload")
    assert portal.post(path, json={"container_id": 37181}).status_code == 403
    first = portal.post(path, json={"container_id": 37180})
    second = portal.post(path, json={"container_id": 37180})
    assert first.json() == second.json()
    upload = uploader.upload.call_args.args[0]
    downloaded = portal.get(download_path(run, "download"))
    expected = (FIXTURES / "expected" / "proteomics_astral1_37180.csv").read_bytes()
    assert first.status_code == 200
    assert uploader.upload.call_count == 1
    assert downloaded.content == expected
    assert b64decode(upload.resources[run["filename"]]) == downloaded.content
    assert b64decode(upload.resources["parameters.json"]) == portal.get(download_path(run, "parameters")).content


def test_portal_pins_non_employee_and_isolates_runs(portal):
    pinned = {"Test-Actor": "pinned"}
    assert portal.get("/api/orders", headers=pinned).status_code == 403
    assert portal.post("/api/orders/refresh", json={}, headers=pinned).status_code == 403
    denied = portal.post("/api/orders/select", json={"container_ids": [37181], "source": "Order items"}, headers=pinned)
    assert denied.status_code == 403
    draft = plate_draft(portal, [37180], headers=pinned)
    draft["method"] = {}
    draft["user"] = "spoofed"
    response = portal.post("/api/queue/runs", json=draft, headers=pinned)
    assert response.status_code == 200, response.text
    run = response.json()
    assert run["parameters"]["user"] == "testuser"
    assert portal.get(download_path(run, "parameters")).status_code == 404
    assert portal.get(download_path(run, "parameters"), headers=pinned).status_code == 200

    draft["rows"][0]["container_id"] = 37181
    assert portal.post("/api/queue/runs", json=draft, headers=pinned).status_code == 403


def test_mixed_order_sources_preserve_placement_and_allow_plate_filter(portal):
    selected, vials = admitted_rows(portal, [37183], kind="Vial", source="All container samples")
    assert selected["modes"] == ["Vial", "Plate"]
    assert len(vials) == 4
    response = portal.post(
        "/api/orders/samples",
        json={
            "selection_id": selected["id"],
            "queue_type": "Plate",
            "generations": [0],
            "plate_ids": [50003],
        },
    )
    assert response.status_code == 200
    assert {row["plate_id"] for row in response.json()["rows"]} == {50003}


def test_converted_queue_uses_only_samples_from_the_authorized_selection(portal):
    selected, plate_rows = admitted_rows(portal, [37180])
    filters = {
        "selection_id": selected["id"],
        "queue_type": "Vial",
        "generations": [item["id"] for item in selected["generations"]],
        "plate_ids": [],
        "plates_as_vials": True,
    }
    response = portal.post("/api/orders/samples", json=filters)
    assert response.status_code == 200, response.text
    rows = response.json()["rows"]
    assert {row["sample_id"] for row in rows} == {row["sample_id"] for row in plate_rows}
    assert response.json()["placement"]["on_plate"] == 0
    assert portal.post("/api/orders/samples", json={**filters, "queue_type": "Plate"}).status_code == 422

    combo = choose_combo(
        portal.get("/api/bootstrap").json(),
        tech_area="Proteomics",
        instrument="ASTRAL_1",
        sampler="Vanquish",
        queue_type="Vial",
        plate_layout="Vanquish_54",
        pattern_name="standard",
        qc_layout_name="standard",
    )
    draft = queue_draft(combo, rows, selection_id=selected["id"])
    assert portal.post("/api/queue/runs", json=draft).status_code == 403
    draft["plates_as_vials"] = True
    run = portal.post("/api/queue/runs", json=draft)
    assert run.status_code == 200, run.text
    assert run.json()["parameters"]["queue_type"] == "Vial"
    assert len([row for row in run.json()["raw"] if row["slot_kind"] == "user"]) == len(plate_rows)

    rows[0]["sample_id"] = 99999999
    assert portal.post("/api/queue/runs", json=draft).status_code == 403


def test_portal_handles_multiple_orders_and_over_capacity(portal):
    draft = plate_draft(portal, [37180, 37181])
    draft["method"] = {}
    response = portal.post("/api/queue/runs", json=draft)
    assert response.status_code == 200, response.text
    assert response.json()["container_ids"] == [37180, 37181]

    overflow = plate_draft(portal, [37200])
    overflow["method"] = {}
    response = portal.post("/api/queue/runs", json=overflow)
    assert response.status_code == 422
    assert "Not enough trays" in response.json()["detail"]


def test_editor_save_checks_the_revision_and_keeps_header_comments(tmp_path, sessions):
    config_dir = tmp_path / "configs"
    copytree(_DEFAULT_CONFIG_DIR, config_dir)
    client = TestClient(editor_app(config_dir, mode="save", authenticate=False), headers=HEADERS)
    draft = client.get("/api/bootstrap").json()
    draft["toml"]["tech_area_defaults"] = "# Test header\n" + draft["toml"]["tech_area_defaults"]
    response = client.post("/api/editor/save", json=draft)
    assert response.status_code == 200, response.text
    assert response.json()["written"] == ["ui/tech_area_defaults.toml"]
    assert (config_dir / "ui" / "tech_area_defaults.toml").read_text().startswith("# Test header\n")
    assert client.post("/api/editor/save", json=draft).status_code == 409
    assert client.get("/api/bootstrap", headers={"Test-Actor": "pinned"}).status_code == 403


def test_editor_review_attributes_the_validated_diff_to_employee(sessions, monkeypatch):
    monkeypatch.setattr("qg.gitlab.settings.load_gitlab_settings", lambda: {})
    submit = Mock(return_value="https://gitlab.example/qg/-/merge_requests/1")
    monkeypatch.setattr("qg.gitlab.config_bridge.submit_config_changes", submit)
    client = TestClient(editor_app(mode="review", authenticate=False), headers=HEADERS)
    draft = client.get("/api/bootstrap").json()
    draft["toml"]["tech_area_defaults"] = "# Test submission\n" + draft["toml"]["tech_area_defaults"]
    draft["description"] = "Record the default settings."
    answer = client.post("/api/editor/review", json=draft)
    assert answer.json()["url"] == submit.return_value
    original, edited, author, description = submit.call_args.args
    assert author == sessions.client.auth.login
    assert description == draft["description"]
    assert edited["ui/tech_area_defaults.toml"] != original["ui/tech_area_defaults.toml"]


def test_editor_validated_pattern_projection_matches_saved_and_fresh(tmp_path, sessions):
    config_dir = tmp_path / "configs"
    copytree(_DEFAULT_CONFIG_DIR, config_dir)
    client = TestClient(editor_app(config_dir, mode="save", authenticate=False), headers=HEADERS)
    draft = client.get("/api/bootstrap").json()
    draft["toml"]["queue_patterns"] += """
[Proteomics.ui_review_pattern]
description = "UI review pattern"
run_QC_after_n_samples = 2
start = ["QC01"]
middle = ["QC01"]
end = ["QC01"]
"""
    validated = client.post("/api/editor/validate", json=draft)
    assert validated.status_code == 200, validated.text
    new = validated.json()["projection"]
    assert any(combo["pattern_name"] == "ui_review_pattern" for combo in new["overview"])
    assert len(new["overview"]) > len(draft["projection"]["overview"])
    saved = client.post("/api/editor/save", json=draft)
    assert saved.status_code == 200, saved.text
    assert saved.json()["projection"] == new == client.get("/api/bootstrap").json()["projection"]
