"""Shared HTTP setup for the queue generator and config editor."""

from pathlib import Path
from urllib.parse import quote

from fastapi import FastAPI, HTTPException, Request, UploadFile
from fastapi.exceptions import RequestValidationError
from fastapi.responses import FileResponse, JSONResponse, Response
from fastapi.staticfiles import StaticFiles

STATIC = Path(__file__).with_name("static")
MAX_UPLOAD = 16 * 1024 * 1024


def web_app() -> FastAPI:
    app = FastAPI(docs_url=None, redoc_url=None, openapi_url=None)

    @app.middleware("http")
    async def browser_requests(request: Request, call_next):
        if request.method not in {"GET", "HEAD"} and request.headers.get("x-qg-request") != "1":
            return JSONResponse({"detail": "Expected a qg browser request."}, status_code=403)
        response = await call_next(request)
        if response.media_type != "text/javascript" and "/assets/" not in request.url.path:
            response.headers["Cache-Control"] = "no-store"
        return response

    @app.exception_handler(RequestValidationError)
    async def validation_error(_request: Request, error: RequestValidationError):
        return JSONResponse(
            {"detail": [{"loc": item["loc"], "msg": item["msg"].split(", input", 1)[0]} for item in error.errors()]},
            status_code=422,
        )

    if STATIC.is_dir():
        app.mount("/assets", StaticFiles(directory=STATIC / "assets"), name="assets")

    @app.get("/", include_in_schema=False)
    def frontend():
        index = STATIC / "index.html"
        if not index.is_file():
            raise HTTPException(503, "Frontend missing. Build it with make web.")
        return FileResponse(index)

    return app


def uploaded_bytes(file: UploadFile) -> bytes:
    data = file.file.read(MAX_UPLOAD + 1)
    if len(data) > MAX_UPLOAD:
        raise HTTPException(413, "Uploads are limited to 16 MiB.")
    return data


def attachment(content: str | bytes, filename: str, media_type: str) -> Response:
    return Response(
        content,
        media_type=media_type,
        headers={"Content-Disposition": f"attachment; filename*=UTF-8''{quote(filename, safe='')}"},
    )
