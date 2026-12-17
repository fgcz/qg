# Contributing

Thank you for improving qg. This repository uses `uv` for environment
management and Zensical for documentation.

## Development Setup

```bash
uv sync
uv run playwright install chromium
uv run pre-commit install --install-hooks
make web
uv run qg-validate
uv run pytest
```

The pre-commit hook runs Ruff, Pyright and deptry. CI also type-checks and builds the Lit frontend with Node 22, runs its tests, and verifies that the packaged assets match the build.
The pre-push hook mirrors the complete CI gate, including coverage, packaging,
an isolated core-only profile and strict documentation. The browser tests run in CI and can be run locally with `uv run pytest tests/gui`. Run the
scheduled security check locally with:

```bash
uv run pre-commit run dependency-audit --hook-stage manual --all-files
```

Run a single test with:

```bash
uv run pytest tests/test_file.py::test_name -v
```

## Documentation

Build or preview the documentation with:

```bash
cd docs
make build
make serve
```

Documentation source lives under `docs/`. Generated site output in `public/` is
not committed.

## Change Notes

Every bugfix or feature MR should add one terse bullet under `## [Unreleased]`
in `CHANGELOG.md`, in the appropriate Keep a Changelog subsection.

## Releases

Only create a release section when cutting a release. When bumping the project
version, run `uv lock` so `uv.lock` records the new version.
