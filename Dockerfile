FROM node:22-bookworm-slim AS frontend
WORKDIR /frontend
COPY web/package.json web/package-lock.json ./
RUN npm ci
COPY web/ ./
RUN npm test && npm run build

FROM docker.io/astral/uv:python3.14-trixie-slim
RUN apt-get update && apt-get install -y git && rm -rf /var/lib/apt/lists/*
WORKDIR /app
COPY pyproject.toml uv.lock .python-version README.md LICENSE ./
COPY src/ ./src/
COPY qg_configs/ ./qg_configs/
COPY --from=frontend /src/qg/web/static/ ./src/qg/web/static/
RUN --mount=type=cache,target=/root/.cache/uv uv sync --locked --no-dev --no-editable
ENTRYPOINT ["/app/.venv/bin/uvicorn", "qg.apps.bfabric_app:app", "--host", "0.0.0.0", "--port", "8000"]
EXPOSE 8000
