# qg browser tests

```bash
uv sync --locked
make web
uv run playwright install chromium
uv run pytest tests/gui
```

The tests launch the packaged browser app against local FastAPI servers. The portal uses synthetic B-Fabric fixtures, including the fixture subdirectories for projects without order items and for derived samples. The HTTP suites in `tests/test_web.py` and `tests/test_web_portal.py` also exercise output equivalence, permissions, replay, and editor actions.

## Usage scenario coverage

The original [portal scenarios](features/) and [local scenarios](../gui_local/features/) are the behavioral reference for these Playwright tests. Two original capacity scenarios share the same over-capacity test because the current GUI reports the error directly in **Edit samples** during automatic generation.

| Browser suite | Scenarios |
| --- | --- |
| [`test_portal_sources.py`](test_portal_sources.py) | Employee and pinned launches, empty and unselected orders, queue types and plate picker, mixed placement, sample sources and generations, project fallback, and valid combinations |
| [`test_portal_settings.py`](test_portal_settings.py) | Polarity and methods, no-QC mode, calibration controls, starting tray and well, tray capacity, QC visit counts, and both plots |
| [`test_portal_output.py`](test_portal_output.py) | Injection overrides, parameter JSON, queue naming, sample membership and order, multi-order runs, dual polarity, Hystar XML, and the workunit resource count |
| [`test_local_queue.py`](test_local_queue.py) | CSV upload, bundled sample tables, plate and timeline views after generation, bundled replay, and uploaded replay with embedded configuration |
| [`test_browser.py`](test_browser.py) | Golden Proteomics download, editor workflows, and additional local editing and replay regressions |
