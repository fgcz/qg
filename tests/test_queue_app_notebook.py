"""The portal notebook executes in-process against the fake B-Fabric session.

The browser scenarios in ``tests/gui`` run the notebook in a server subprocess, so
they neither measure its coverage nor run with the unit suite. This runs every cell
once, in the state an employee sees before selecting an order.
"""

import shutil
from pathlib import Path

import pytest

pytest.importorskip("bfabric")

from qg import bfabric_utils  # noqa: E402
from tests.gui._fake_bfabric import build_test_session  # noqa: E402

pytestmark = pytest.mark.bfabric

_FIXTURES = Path(__file__).parent / "gui" / "fixtures"
_FAKE_INSTANCE_SLUG = "fake.bfabric.test"


def test_portal_notebook_runs_before_an_order_is_selected(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> None:
    cache_dir = tmp_path / _FAKE_INSTANCE_SLUG
    cache_dir.mkdir()
    shutil.copy(_FIXTURES / "projects.csv", cache_dir / "bfabric_container.csv")
    monkeypatch.setenv("QG_CACHE_DIR", str(tmp_path))
    monkeypatch.setattr(
        bfabric_utils,
        "_TEST_SESSION_FACTORY",
        lambda _request: build_test_session(_FIXTURES / "bfabric", is_employee=True, entity_id=None),
    )
    from qg.apps.queue_app import app

    _, defs = app.run()

    assert defs["is_employee"] is True
    assert defs["selected_orders"] == []
    assert defs["full_samples_df"].is_empty()
    assert defs["queue_type_field"].value is None
    assert defs["show_plates_as_vials"] is False
    assert defs["plates_as_vials"].value is False
