# Browser tests

Run `uv run pytest tests/gui` after changing a GUI workflow. The tests start the real FastAPI apps and load the packaged Lit bundle. Run `make web` after changing the frontend.

Use accessible names and visible browser outcomes in Playwright. Exercise queue inputs, permissions and vendor output equivalence with API tests in `tests/test_web.py` and `tests/test_web_portal.py`. Use the synthetic B-Fabric fixtures in `fixtures/` and isolate audit files under the temporary test directory. The Gherkin files record the behavioral requirements from the previous GUI.
