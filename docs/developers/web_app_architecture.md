# Browser app architecture

qg uses Lit web components in TypeScript, a Vite build, FastAPI and Uvicorn. The wheel ships the static bundle, so a wheel install launches without Node. The Docker build has a separate Node stage.

## Development

```bash
uv sync --locked
make web
uv run qg-app-local --port 2718 --no-browser
npm --prefix web run dev              # Vite proxies /api to port 2718
```

Use `qg-editor --preview-only --no-browser` on port 2718 to work on the editor. The development proxy targets one Python app at a time. Use `uv run pytest tests/gui` for browser tests and `uv run python scripts/package_smoke.py` for the wheel check.

## Boundaries

| Code | Responsibility |
| --- | --- |
| `web/src/` | Input workflow, draft sample and config edits, cascading selections, views and Plotly rendering |
| `qg.web.queue` | Parse inputs, look up methods and layout options, generate previews, return files and figure data |
| `qg.web.portal` | B-Fabric sessions, container selection, lineage and plate filters, workunit upload |
| `qg.web.editor` | Preview, save or GitLab review routes, employee access and revision checks |
| `qg.apps` | Reusable queue and editor logic and source/sink integrations |
| `qg.generator`, `qg.queue_builder`, `qg.params_models` | Positioning, queue generation and file formats shared with the command line |

The GUI builds one result per accepted draft. Python retains its resolved parameters, positioned input, vendor file and raw rows. The preview, charts, JSON, workunit and download share that result and its seed. The queue audit is recorded on download or successful workunit upload. The server stores recent previews in memory for up to one hour and keeps the newest 32. It runs as a single Uvicorn worker. After a restart or expiry, regenerate the preview from the browser draft.

The portal and editor keep their existing ASGI entry points and use relative asset and API paths under their reverse-proxy prefixes. Portal run IDs are bound to the authenticated B-Fabric identity and launch context. Only employees can browse the order cache and use the authenticated editor. The editor keeps its browser draft until reload and checks the configuration revision before save or review.

See [Deployment](deployment.md) for the image and portal routing and [User Modes](user_modes.md) for B-Fabric access rules.
