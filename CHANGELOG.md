# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).

## [Unreleased]

### Added
- Add the FGCZ logo to the queue and configuration editor headers.
- Guide configuration edits through their prerequisites and offer draft-aware reference choices in tables and TOML.
- Create missing configuration entries from unresolved table references and return to the original cell.

### Changed
- Use the order table's column filters and show Refresh projects beside Jump to results.
- Keep queue seeds, the active view and table settings through edits, and provide explicit reshuffling and saved-run input modes.
- Pin checked B-Fabric orders under the table headers, and add compact queue controls, linked plot details and run statistics.
- Refresh configuration summaries after validation and save, and link validation issues to table cells or TOML lines.
- Preserve editor context across tabs, with TOML section navigation, filtered row creation, deletion undo and configuration previews.
- Replaced the local queue app, B-Fabric queue app and configuration editor with a shared Lit/Vite frontend served by FastAPI.
- Use compact Tabulator grids for configuration editing, queue previews, sample editing, and B-Fabric order selection.
- Use CodeMirror with TOML highlighting and line numbers in the config editor.
- Remove repeated tab titles and tighten spacing above config tables and TOML fields.
- Remove repeated queue tab titles and group sample controls above the grid.
- Show a run summary and a foldable, syntax-highlighted JSON view in the Parameters tab.
- Show sample counts and an injection breakdown in the Parameters summary.
- Keep selected orders in the first rows of the B-Fabric order table and add a Clear selection button.
- Use dropdown filters for categorical columns such as Technology and Sample type.

### Fixed
- Validate GUI queue settings before export, preserve sample edits across plate-to-vial conversion, and require an explicit B-Fabric upload target for multiple orders.
- Assign blank plate trays automatically and ask before importing incomplete plate data as vials.
- Keep Visualizations and its chart settings in place when queue inputs change.
- Browser launchers select another port when the default is occupied. Repeated editor preview launches reopen the matching server.
- Read authenticated B-Fabric requests correctly and scope session cookies to the configured portal paths.

## [0.14.0] - 2026-12-10

### Added
- Portal **Edit Samples** tab offers **Run plate samples as vials** for orders with plate-registered samples, so samples moved off the plate can be queued as a Vial queue.

### Fixed
- Locked dependencies with known vulnerabilities upgraded (authlib, joserfc, urllib3, certifi; dev: virtualenv, filelock, msgpack).

## [0.13.2] - 2026-10-27

### Added
- Metabolomics queue pattern `normal`: as `standard`, plus the dilution series at the end of the queue.

### Changed
- Documentation site is built with Zensical instead of MkDocs Material; `mkdocs.yml` is unchanged.

## [0.13.1] - 2026-10-19

### Changed
- Metabolomics queue patterns: the former `standard` pattern (periodic dilution-series blocks) is renamed `standardextended`; a new `standard` pattern keeps the start dilution series but has no dilution blocks in the middle of the queue.

## [0.13.0] - 2026-09-21

### Fixed
- Portal **Order items** now include samples derived from ordered samples (B-Fabric child samples), so a Metabolomics plate holding only child samples can be selected for a Plate queue.
- Portal **All container samples** keeps plate placement instead of presenting every sample as a Vial.

### Added
- Portal shows the sample placement of the admitted samples (injection plates, storage boxes, loose) and the number of child samples admitted via lineage, on one line.
- Portal offers a **Sample generations** picker (original, child, grandchild, ...; all selected by default) whenever an order spans several lineage generations.
- Portal jumps to ✎ Edit Samples and shows the error there when the queue does not fit the sampler's positions.

## [0.12.1] - 2026-09-08

### Changed
- Renamed the PyPI distribution to `ms-qg`, since PyPI does not allow the name `qg`. The import package, the `qg`/`qg-*` commands and the `bfabric` extra are unchanged; only the install command differs (`pip install ms-qg`).

## [0.12.0] - 2026-09-08

### Added
- Published `qg` to PyPI, so `pip install qg` works as the README documents.

### Fixed
- Ship `qg_configs/` inside the wheel, so an installed `qg` can load its default configs instead of failing on a path that only exists in a source checkout.
- Lowered `requires-python` to >=3.13, so installing on a current interpreter no longer resolves to no candidate versions.

## [0.11.1] - 2026-08-27

### Changed
- Type-checked `bfabric_utils.py` with pyright, so B-Fabric API drift fails at pre-commit instead of at upload time.

### Fixed
- Fixed portal workunit upload, which failed with a `TypeError` against the current bfabricPy feeder API.

## [0.11.0] - 2026-08-26

### Added
- Added a portal sample-source picker for loading order items or every sample in a B-Fabric container, with sample-type summaries.

### Changed
- Upgraded `bfabric` to 1.20.0, which drops the SOAP (zeep) backend and moves Starlette to the 1.x line.
- Guided queue setup from the source-derived queue type through compatible samplers to instruments.
- Reduced B-Fabric sample loading to one bounded set of reads per selected container and source.
- Refreshed all locked dependencies, including the bfabricPy revisions and the Playwright pin the CI browser image tracks.

### Fixed
- Added Start Tray and `no_layout` guidance to plate/QC position collision errors.
- Made local portal launch targets select the intended B-Fabric instance explicitly.
- Excluded non-ordered container samples, including facility-added QC samples, from the portal queue by default.
- Cleared the Starlette advisory that kept the dependency audit off the blocking hooks.

### Removed
- The `hatchling<1.32` build constraint, no longer needed now that the `bfabric` pin carries the corrected readme path.

## [0.10.3] - 2026-08-11

### Fixed
- Pinned the build backend to `hatchling<1.32`, which rejects the pinned `bfabric` revision's readme path and broke every B-Fabric install.

## [0.10.2] - 2026-08-11

### Added
- `Vanquish` / `xcalibur_sii` pairing for Exploris_1, Exploris_2 and Ascend_1, for the newly installed LC systems.
- `make sync`, which reconciles `main` across the GitHub and GitLab repos and merges the config editor's merge requests.
- `make release`, which bumps the version, dates the changelog, and pushes the tag that publishes the deployment image.

## [0.10.1] - 2026-07-30

### Added
- `{queue_name}` placeholder for the instrument `path_template`, so queues that share a user, date and container no longer write into the same data folder.

  Four queues generated for the same project, on the same day, by the same user all rendered
  `…\Proteomics\ASTRAL_1\wolski_20260729`. QC file names carry no `sample_id` and run numbering
  restarts at 1 per queue, so every queue emitted `20260729_001_C3000_autoQC01.raw` into that one
  directory and the fourth acquisition overwrote the first. `queue_name` defaults to the queue's
  hex RNG seed and can be overridden by the operator in both apps; it is never empty.

### Changed
- `path_template` placeholders are now validated against `{container}`, `{user}`, `{date}`, `{queue_name}`. An unknown placeholder previously passed `qg-validate` and failed mid-run with a `KeyError`.
- `user` and `queue_name` are sanitized to `[A-Za-z0-9._-]` (max 32 characters) because both become data-path segments: unsafe runs collapse to `_` (`Hello World` -> `Hello_World`) and the sidebar shows the result once the field loses focus. `queue_name` falls back to the seed when nothing usable remains.
- Removed the blank band above the sidebar's "Queue Generator" heading.

## [0.10.0] - 2026-07-29

### Added
- Standalone `qg-assign-positions` command and public positioning API for auditable vial-to-plate assignment.

### Changed
- GitHub Actions and staged pre-commit hooks now enforce the same linting, type, dependency, coverage, packaging, core-profile, GUI, marimo, and strict documentation checks.
- GitLab release builds now wait for the non-browser test and static-quality gate before writing an OCI archive to NFS.
- Queue inputs now require embedded version/config provenance, and `QueueGenerator` requires an explicitly supplied configuration plus positioned input.
- Package metadata is now required at import and is the single source for queue version provenance.
- B-Fabric composition checks now use sample reference IDs without loading full sample entities.
- Audit artifacts in `~/.qg/logs` are now written as `*_source_queue.json`, `*_positioned_queue.json`, and `*_raw_queue.csv` at the download/upload/CLI commit point (previously a single `*_params.json` saved during generation).
- Generated plate IDs are now deterministic sequential integers (by tray order) instead of process-dependent hashes.
- Plate cells now store only `plate_id` and `grid_position`; row/column and flat vendor indices are derived from `grid_position` and validated against the selected plate layout.

### Fixed
- Archived queue inputs with a `null` seed can be loaded while retaining a concrete reproducibility seed downstream.
- All plate samplers now reject cells that reference an unknown plate during positioning.
- Plate wells outside the selected layout are now rejected during positioning instead of silently generating an instrument position for a well that does not exist.
- Vial queue type now offers only off-plate samples; for an order holding both plate and vial samples, plate-resident samples are no longer duplicated into the vial queue.

## [0.9.5] - 2026-07-20

### Fixed
- Proteomics `autoQC02` injection volume corrected to 2.0 µL (per CWL).

## [0.9.4] - 2026-07-17

### Added
- Portal app shows a neutral note when an order contains both plate-resident and standalone (vial) samples.

### Fixed
- Portal app: the plate-subset picker is now shown only in Plate mode (in Vial mode it had no effect on the queue).

## [0.9.3] - 2026-07-14

### Changed
- Renamed the Proteomics `QC03`/`autoQC03` QC sample to `QC02`/`autoQC02` across queue patterns, QC layouts, method files, and `samples.csv`.

## [0.9.2] - 2026-07-13

### Changed
- Portal apps now route uvicorn/marimo/starlette server logs into the loguru file sink (`~/.qg/logs`); high-volume access logs stay on stdout.

### Fixed
- Config editor `--preview-only` no longer requires B-Fabric credentials, fixing the `queue-gen-editor-local` startup crash (`Bfabric.connect()` / `.bfabricpy.yml` not found).

## [0.9.1] - 2026-07-10

### Added
- `no_layout` ("as-is") QC option is now available for **Vial** queues too, not just Plate — queues the samples exactly as provided, with no QC injected or wells reserved.

### Changed
- `no_layout` availability is now configurable per tech area via `allow_no_layout` in `ui/tech_area_defaults.toml` (default on); it is hidden for **Proteomics**, which always wants QC.

## [0.9.0] - 2026-07-09

### Added
- Config validation (`qg-validate` and the editors' Validate) now rejects a queue pattern whose QC samples and `default` share no common method name for some instrument/polarity — e.g. a DDA-only QC mixed with a DIA-only QC — which would otherwise pass validation but leave the method dropdown empty and no run buildable.
- Config editor preview-only mode (`make editor-preview`): validate and reload configs in the browser without saving to disk or opening a GitLab review.
- Sample-name suffix dropdown in the Sample Editor: appends a tech-area-specific prep suffix (`enriched`/`total`/`lip` for Proteomics) to every sample name; QC injections are unaffected. Configured via `sample_name_suffixes` in `ui/tech_area_defaults.toml`.
- `no_layout` QC option in Plate mode (all tech areas): generates the plate exactly as provided — no QC injected, no wells reserved — for plates that arrive full of samples. The Pattern picker is hidden when it is selected.

### Changed
- Metabolomics `cal_series` pattern now interleaves QC and standard injections (`108mix_AA`/`108mix_OAP`, `pooledQC`, dilution series, `blank`) with the calibration series, and repositions the standards in the well QC layout.
- Renamed the "Sample Selection" tab to "✎ Edit Samples" and moved it to the front (both apps); the app still opens on Queue Preview.
- Internal: extracted the shared config-editor core into `qg.apps.editor_core` (reused by the separate `qg-dash` package) and deduplicated the portal/local queue-app notebooks into `queue_app_shared.py`; no user-visible change.
- QC layout rows in `qc_layouts_well.csv` must now fully specify `sample_id`/`tray`/`row`/`col`; the all-blank placeholder row is no longer accepted (it could not be saved via the config editor anyway).

### Removed
- The `noqc` QC-layout placeholder rows from `qc_layouts_well.csv`. Use the new `no_layout` option (or the `noqc` pattern under a real layout) to run without QC.

### Fixed
- Portal app no longer crashes at startup when no B-Fabric container cache exists yet; the project list renders empty until "Refresh Projects" populates it.
- GitLab settings loader no longer crashes with a cryptic `IsADirectoryError` when a directory sits at the settings path (e.g. `~/.qg_settings.toml`); it now requires an actual file.
- B-Fabric "Storage" plates (`type == "Storage"`, e.g. Box 8x8 extract boxes) are no longer treated as injection plates: they never appear in the plate picker, no longer make an order look like a plate order, and their samples fall back to vials.

## [0.8.1] - 2026-06-30

### Changed
- The `Proteomics.simple_clean` queue pattern now ends with an extra `clean` injection after the closing QCs.
- Renamed and reordered the Metabolomics/Lipidomics dilution-series QCs (now `pooledQCDil2`–`pooledQCDil7`, numbered so `pooledQC`=QC1 and concentration decreases to QC7) across the `standard` patterns, well QC layouts, and `samples.csv`, and added a lead-in `blank` to the Lipidomics `standard` start.

## [0.8.0] - 2026-06-29

### Added
- Exported params JSON is now self-contained: it embeds `qg_version` and a minimal `resolved_config` snapshot (the one pattern/instrument/sampler/layouts/QC/format + samples + methods the run used), so `qg params.json` regenerates the queue byte-for-byte without `qg_configs/`; `--prefer {embedded,external}` selects the config source and a config/version mismatch warns.
- Two bundled, self-contained example runs ship under `qg.examples.params` (`repro_proteomics_12.json`, `lipidomics_standard.json`), each runnable directly with `qg <file>.json`.
- Local app reproduce mode: load a `params.json` (or pick a bundled self-contained example) to regenerate that exact queue from the file's embedded configuration; the sidebar controls are replaced by a read-only "Reproducing a saved run" summary.
- JASMS-manuscript figure- and screenshot-reproduction scripts now ship in the public repo under `docs/examples/figures/` (with a README), so every published figure regenerates from the `qg` engine alone; figure deps added to the `docs` dependency group (matplotlib, kaleido, pillow).
- `qg-config-authoring` skill documenting the cross-file edits for the recurring config tasks (new technology, instrument, plate layout + QC samples + pattern, output format), plus `test_config_authoring.py` that builds a `Testing_v3` config from scratch in a temp dir and asserts it loads, validates, and generates queues via the Python API and the `qg` CLI.
- Local app can load bundled example sample tables: pick a vial/plate example from a dropdown to load it directly, or download it as an editable template. Examples ship in the wheel under `qg.examples.sample_tables` (mirrored by `docs/examples/`).
- Acquisition-timeline visualization colours QC injections by *type* via a new optional `qc_class` column on `samples.csv` (e.g. *Pooled QC*, *QC dilution series*, *EquiSPLASH (IS)*; falls back to `sample_type` when unset, and is display-only — never written to the instrument queue), and adds a positive/negative **polarity** track for dual-polarity (metabolomics/lipidomics) runs. QC/blank tiles are also drawn with a diagonal hatch so scaffolding reads as a different *kind* from the solid biological-sample tiles at a glance.
- GitHub Actions workflows mirroring the GitLab pipeline: `ci.yml` runs the test suite (unit, core/no-bfabric, GUI, marimo-check) on PRs and `main`, and `publish.yml` builds the multi-arch image and pushes it to the GitHub Container Registry on `v*` tags, gated on the test suite passing first.

### Changed
- Acquisition timeline: the "Color by" mode *Group* is renamed *Injection class* (it now colours QC by type as well as samples by group), and per-injection detail is shown on hover only rather than crammed onto the tiles, keeping the strip legible at 50+ injections.
- The Supporting-Information worked-lipidomics-queue figure is now a scripted screenshot of the app's own *Acquisition Timeline* (captured by `shot_viz.py` after loading the bundled `lipidomics_standard.json` in reproduce mode), so the figure and the live GUI share one renderer and cannot drift.
- README restructured for the standalone audience: leads with the hosted live demo (`apps-dev.bfabric.org/queue-gen-local/`) and the local app/CLI; all B-Fabric/portal material (install, portal run, cache seeding, deployment) consolidated into a single `docs/bfabric.md` and linked once.
- Fixed absolute `gitlab.bfabric.org` links in `docs/` that point to files in this repo (README, AGENTS, `src/`, `docs/examples/`) to relative paths so they resolve on the public GitHub mirror.

### Removed
- `docs/examples/figures/make_lipidomics_queue_figure.py` — the worked-queue figure is captured from the GUI's own timeline instead of a separate matplotlib plot.

## [0.7.0] - 2026-06-24

### Added
- Standalone, B-Fabric-free local queue app (`qg-app-local`, `apps/queue_app_local.py`): upload a CSV/XLSX sample table, configure the queue with the same controls, preview it, and download the queue + params JSON locally — no FGCZ portal required.
- `qg[bfabric]` optional extra: the B-Fabric/portal packages (`bfabric`, `bfabric-asgi-auth`, `bfabric-rest-proxy`, `fastapi`, `starlette`, `python-gitlab`) are no longer core dependencies, so `pip install qg` (and `import qg`) works without them; install `qg[bfabric]` for the portal app, workunit upload, and the GitLab launcher.
- Optional `seed` queue parameter for reproducible randomization: used when set in the params JSON, otherwise a seed is drawn at generation and recorded back into the exported params JSON / B-Fabric workunit so any `random`/`blocked`/`blocked_uniform` run can be reproduced.
- Randomization mode `blocked_uniform`: spreads each `grouping_var` group evenly across the whole queue (fair-share interleave) instead of front-loading complete blocks like `blocked`, avoiding majority-only tail injections for unbalanced group counts.
- Visualizations tab (formerly **Show Plate**) with two sub-views — a *Plate Layout* map that can color wells by `grouping_var` as well as sample type, and an *Acquisition Timeline* strip colored by group or QC cadence — each annotated with a correlation-ratio (η²) balance score reporting how well randomization decorrelated group from plate and queue position.
- Unit tests for `queue_app_shared` (`synthesize_local_orders`, `build_queue_input`, `generate_queue`, filename helpers); a BDD smoke test for the standalone local app end-to-end (upload CSV → generate → download, no B-Fabric); and unit tests for `qg.utils`, `qg.writers`, `qg.artifacts`, and `read_queue_input` error paths.

### Changed
- Both queue apps now share a B-Fabric-free pipeline core (`apps/queue_app_shared.py`) and swappable source/sink integrations under `apps/integrations/` (`local_samples`, `bfabric_samples`, `bfabric_workunit`, `bfabric_context`); the portal app is unchanged for users.
- `synthesize_local_orders` extracted from the local-app notebook into `queue_app_shared`, making the container-id synthesis from an uploaded table testable in isolation.
- Visualizations: the η² balance scores (group vs. queue position and group vs. plate position) are now computed within each container and averaged across containers, since randomization never crosses container boundaries; a single global score over a multi-container queue was inflated by the by-design separation between projects.
- Acquisition-timeline visualization: the color legend no longer overlaps the x-axis title (moved below it with extra bottom margin).
- Local queue app shows the uploaded sample table filename, and the 80-sample examples now distribute groups across their generated trays/plates.
- Portal workunit builder `gather_workunit_parameters` now requires a generated `QueueInput` and always returns `CreateWorkunitParams` (the `| None` no-queue branch moved to the call-site precondition, which the upload flow already guarantees).
- `QueueGenerator` exposes a public `plate_layout` property so the shared app core no longer reaches into the private `_plate_layout` attribute.
- GUI test suite runs a fast `marimo check` sanity gate before spawning the app, so a notebook graph error (e.g. a variable defined in multiple cells) fails in <1s instead of after the full browser suite.
- Extended `test_cli.py` with `qg` error-path coverage (missing input, malformed JSON, unknown instrument), a `qg-app-local` launcher smoke test, and `--help` smoke tests for the `qg-find-projects`/`qg-refresh-cache` (qg[bfabric]) entry points.
- Refactored `test_queue_structure.py` to exercise the public `build_multi_container_queue_structure` API instead of private helpers.
- JASMS article workflow now sources the abstract from `jasms_article.Rmd` and builds both ACS PDF and DOCX drafts from the same markdown pipeline.

### Fixed
- `generate_queue` tray-overflow error enrichment now fires: the substring check was `"Not enough tray positions"` but the generator raises `"Not enough trays (N) for M plates"` — corrected to `"Not enough trays"` so the user-friendly message reaches the UI.
- Queue app (portal): selecting an employee order with no samples now shows a warning callout instead of silently proceeding.
- Lipidomics default injection volume corrected from 3.5 µL to 3.0 µL for all sample types (user samples, blanks, pooled QC, dilution series, EquiSPLASH, NIST).
- Local sample upload: non-aliased headers with mixed case (e.g. `Container_ID`) are now lower-cased on the fallback path, so they match their canonical snake_case column instead of raising a missing-column error.
- Local sample upload: the CSV/XLSX reader now catches only `polars`/`fastexcel` reader errors (instead of a broad `except Exception`) when surfacing an unreadable file as a friendly error.

## [0.6.1] - 2026-06-09

### Fixed
- Config: added the missing `Lipidomics`/`QEXACTIVEHF_2` instrument (methods file + `instruments.csv` row) so the instrument offered in the queue app's Lipidomics menu can actually generate queues instead of failing at lookup.

## [0.6.0] - 2026-06-08

### Added
- Headless GUI test suite for the queue app under `tests/gui/` (pytest-bdd + Playwright), hermetic by default with an optional Tier-B suite against `fgcz-bfabric-test.uzh.ch`.
- Queue app: **Show Plate** tab visualizing the plate layout and generated queue positions, colored by sample category and (for multi-order queues) shaped by order, with per-well hover details.
- Documentation site (MkDocs Material) published to GitLab Pages via a CI `pages` job.
- `LICENSE` (Apache-2.0), `CITATION.cff`, and `CONTRIBUTING.md` at the repo root.
- Per-tech-area UI defaults (User field, pre-checked polarities, and the B-Fabric order-browser Area filter) now live in `qg_configs/ui/tech_area_defaults.toml` and are editable from the config editor's new **Tech Area Defaults** tab.

### Changed
- Documentation overhaul: `README`, `docs/reference/config.md`, `docs/reference/algorithm.md`, `qg_configs/README.md`, and the config ER diagram now reflect the current `core/{structure,position,formatting,methods}` + `ui/` layout and pipeline.
- README de-duplicated against the docs: the parameters JSON schema, config-files table, and deployment procedure now live solely in `docs/` and are linked from the README rather than copied.
- Docs site: dropped the PlantUML diagrams (and their CI render step); the pipeline is described in `docs/reference/algorithm.md`. Site emits plain `.html` (browsable from disk).
- Queue app: session banner now shares the top row with the Refresh Projects button, the "Order Selection" heading is removed, and the order table shows 5 rows per page — saving vertical space.
- Queue app: the User field now defaults to the logged-in user for every technology except Proteomics (which keeps `analytic`); employees can still edit it.
- Queue app: opening the app from a B-Fabric order now aligns the Tech Area to that order and, for employees, pre-selects it in the order table — fetching it on the fly (no full refresh) if it isn't cached yet — so the launching order's samples load immediately.
- CI: split tests into parallel `test:unit` / `test:gui` jobs on the Playwright image with uv download caching — ~35% faster pipelines.

### Fixed
- Docs: corrected the queue-parameters JSON schema (README, AGENTS.md, `docs/reference/`) to match `params_models.py` — `{parameters, queue}` with `tech_area`, `queue_type`/`plate_layout`/`qc_layout_name`, string `randomization`, and nested `batches`/`samples`/`cells`; Hystar output is `.xml`.
- Tests: the `cal_series` concentration-grid GUI scenario no longer flakes under CI load — its QC Layout option wait now uses the suite's 15s marimo round-trip budget instead of Playwright's 5s default.
- Queue app: the selected-orders banner now renders again — its `mo.md` output was previously discarded inside `if/elif/else` branches.
- Queue app no longer crashes building queues where a grouping variable (or tray) first appears after the 100th row; polars now scans the full row set for schema inference.

### Removed
- Removed the obsolete `test_data/` validation corpus and the `qg-tools` CLI (`sld_to_csv`/`compare`/`summarize`/`merge`) and `tools_apps` marimo app that only served it.

## [0.5.5] - 2026-06-04

### Fixed
- `Sample Type` column now emits Xcalibur-accepted values (`Unknown`/`Blank`/`QC`/`Std Bracket`) instead of lowercase internal names, so Metabolomics sequences import without sample-type errors.
- Queue app: the Vial/Plate dropdown is now labelled "Queue Type" (was mislabelled "Sample Type").

## [0.5.4] - 2026-06-02

### Added
- **End-of-queue marker**: the last file of each container subqueue gets an `_eoq` suffix (so downstream QC can detect end-of-queue from filenames). Toggle via `mark_end_of_queue`, default on.

## [0.5.3] - 2026-05-22

Consolidated re-release of the 0.5.x line; 0.5.0–0.5.2 were never properly deployed.

### Added
- `QG_GITLAB_URL` / `QG_GITLAB_PROJECT` env vars supply the config editor's GitLab settings, so no `.qg_settings.toml` is required.
- **Start tray** dropdown also available in plate mode, so QC-layout collisions on the default tray can be resolved from the GUI.

### Changed
- Config editor refuses non-employees; MRs are attributed to the requesting employee's B-Fabric login (the free-text author input is gone).
- Marimo bumped to `>=0.23.7` to fix `Invalid session id` errors (marimo PR #9364).

### Fixed
- Authenticated B-Fabric users are no longer rejected with "Authentication required" — workaround for marimo 0.23.4 coercing `scope["user"]` into a plain dict before cells see it.
- Config editor no longer rejects authenticated users: its session cookie path now matches the `/queue-gen-editor` deployment prefix (was scoped to `/qg-editor`, so the browser never sent it back).
- Config editor no longer drops per-technology overlays (e.g. `[xcalibur_sii.columns.Metabolomics]`) when saving `output_formats.toml`. `OutputFormatsConfig.to_dict` now re-nests `columns_by_tech` under `columns`, matching the on-disk shape that `from_dict` expects.

## [0.5.2] - 2026-05-22 [YANKED]

Never deployed — tag was placed on the `0.5.1` commit by mistake (`pyproject.toml` at the tag still reads `0.5.1`). Superseded by `0.5.3`.

## [0.5.1] - 2026-05-22 [YANKED]

Never properly deployed — shipped a broken authentication flow (marimo 0.23.4 `scope["user"]` coercion). Superseded by `0.5.3`.

## [0.5.0] - 2026-05-21 [YANKED]

Never properly deployed. Superseded by `0.5.3`.

## [0.4.4] - 2026-05-21

### Added
- `noqc` QC layout for Metabolomics and Lipidomics — pick it to skip all QC injections. The Queue Pattern dropdown is hidden when this layout is selected.
- Metabolomics calibration series: `cal1..cal7` samples (`sample_id` unique, shared `sample_name=cal`, `sample_type=standard`, `levels=1..7`), a new `cal_series` QC layout (Vanquish_54 / Plate_96, tray Y row D), and a `Metabolomics.cal_series` queue pattern that bookends the user samples with the cal dilution series.
- `{level}` and `{concentration}` placeholders in `file_name_template`. The Metabolomics cal templates render as `..._cal_<level>_<concentration>_<polarity>`; runs of consecutive underscores in the rendered filename collapse to one so an empty `{concentration}` does not produce `__`.
- Per-level concentration GUI in the queue app: shown when the selected QC layout contains `standard`-type samples (currently only Metabolomics `cal_series`). Numeric value 1..999 + unit dropdown (`pmol`/`nmol`/`umol`/`pgml`/`ngml`/`ugml`); persisted on `QueueParameters.level_concentrations` (round-trips through `params.json`).
- QC Positions sidebar table gains a `visits` column showing how many times each well is injected in the generated queue (well-plate samplers). Wells defined by the layout but unused by the chosen pattern surface as `0`. Tip-plate samplers still show only the range — per-range counts deferred.
- `samples.csv` gains `sample_type` (`unknown`/`blank`/`qc`/`standard`) and `level` columns for explicit downstream-analysis categorisation. Loaded onto `Sample.sample_type` / `Sample.level` and carried through `QueueRow.sample_type` / `QueueRow.level`.
- Per-technology output-column overrides in `output_formats.toml` via nested `[<format>.columns.<TechArea>]` sub-tables, merged over the base column map at write time.
- Metabolomics xcalibur_sii output now includes `Sample Type` and `Level` columns; other technologies are unchanged.

### Changed
- `samples.csv`: replace literal sample IDs in `file_name_template` with `{sample_name}` to remove copy/paste duplication. Rendered filenames are unchanged.
- Internal: `QueueRow.sample_type` (formerly `"user"|"qc"`, used during position generation) renamed to `QueueRow.slot_kind`. The `sample_type` field now carries Alaa's downstream-analysis classification.
- `samples.csv` column and pydantic field `levels` → `level` (singular, since the value is per-row); placeholder `{levels}` → `{level}`. Output column header was already singular.

### Fixed
- File names no longer render with `__` when a placeholder (typically `{concentration}` for a `standard` sample) is unset; consecutive underscores in the rendered filename collapse to one (e.g. `cal_3__pos` → `cal_3_pos`).
- `QCSampleWell` now rejects layout rows with partial position fields outside the `noqc` placeholder, so typos in `qc_layouts_well.csv` raise at config-load time instead of being silently dropped.
- Cross-config validation now fails on `[<format>.columns.<TechArea>]` overlays whose tech_area is not present in `samples.csv`, preventing silently-unused overlays from spelling mistakes.
- QC Positions sidebar preview now shows only the QC samples actually referenced by the selected pattern (effective layout = QC layout ∩ pattern). Previously it surfaced every layout-declared position regardless of pattern; under `noqc` pattern the join against `raw_queue_df` produced misleading `visits` counts driven by user samples sharing the same wells.

## [0.4.3] -- 2026-05-14

### Added
- `BfabricHelper.get_container_composition()` returns a three-state classification (`has_plates`, `has_vials`) for a B-Fabric container.

### Changed
- Drop the stale "at bottom of the table" hint from the Order Selection heading in the queue app.

### Fixed
- Mixed plate+vial orders no longer block vial-only samplers in the queue app — Sample Type now reflects what the order actually contains, not just whether any plate exists.

## [0.4.2] -- 2026-05-11

### Changed
- Metabolomics config updated.

## [0.4.1] -- 2026-05-08

### Fixed
- Lock the `User` field to the B-Fabric login for non-employees.
- Silence marimo "Permission denied" warnings on read-only HOME by redirecting `XDG_CONFIG_HOME` / `XDG_STATE_HOME` to `/tmp` before marimo imports.

## [0.4.0] - 2026-05-08

Multi-instance B-Fabric support: PROD and TEST no longer overwrite each other.

### Added
- `qg-refresh-cache` CLI: refreshes container caches per configured B-Fabric instance using `feeder_user_credentials`. Bare invocation lists instances; `--all` or explicit URLs runs them.
- `QueueParameters.bfabric_instance` stamped on saved `params.json` for provenance.

### Changed
- Container cache is per-instance: `<root>/<instance-host>/bfabric_container*.csv`. Root defaults to `<repo>/bfabric_cache`, override with `$QG_CACHE_DIR`. Re-run `qg-find-projects` once per instance.
- `qg-find-projects` uses bfabricpy's `@use_client` instead of hardcoded `PRODUCTION`.
- Authenticated banner shows the instance host alongside the login.

### Fixed
- Non-employee users can load plate-typed orders; shared-plate samples are filtered to the user's container.

## [0.3.2] - 2026-04-22

### Fixed
- Bumped `bfabric-asgi-auth` (and sibling `bfabric` / `bfabric-rest-proxy` packages from the same `bfabricPy` repo) to pick up the fix that respects `scope["root_path"]`, so the app works correctly when bound behind a reverse proxy at a non-root path.

## [0.3.1] - 2026-04-21

### Changed
- CI `build` job now cross-builds an `arm64` OCI image on the `amd64` GitLab runner via `buildah bud --platform linux/arm64`, matching the ARM64 deploy target. Requires `qemu-user-static` + registered `binfmt_misc` handlers on the runner host (one-time admin setup, kernel-global).
- `qg-find-projects` now includes orders in the `processed` state when listing active projects.

## [0.3.0] - 2026-04-20

### Changed
- Modernized B-Fabric authentication to use upstream `BfabricUser` from `bfabric-asgi-auth`.
- Bumped `bfabric` to 1.18.0 and refreshed related auth dependencies.

## [0.2.0]

Initial tracked release.
