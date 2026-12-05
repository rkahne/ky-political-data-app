"""Kentucky Political Data API.

Run (dev, with the SSH tunnel open):
    .venv/Scripts/uvicorn app.main:app --reload
"""

from contextlib import asynccontextmanager

from fastapi import FastAPI
from fastapi.middleware.cors import CORSMiddleware
from fastapi.middleware.gzip import GZipMiddleware

from . import db, lookups
from .routers import admin, auth, districts, elections, fundraising, geo, legislation
from .settings import settings


@asynccontextmanager
async def lifespan(_: FastAPI):
    db.open_pool()
    lookups.load()
    yield
    db.close_pool()


app = FastAPI(title="Kentucky Political Data", lifespan=lifespan)
app.add_middleware(GZipMiddleware, minimum_size=1024)
# Same-origin in production (nginx) and dev (Vite proxy); CORS stays read-only so
# cookies are never usable for cross-site writes.
app.add_middleware(CORSMiddleware, allow_origins=settings.cors_origins, allow_methods=["GET"])
app.include_router(elections.router)
app.include_router(geo.router)
app.include_router(legislation.router)
app.include_router(fundraising.router)
app.include_router(auth.router)
app.include_router(districts.router)
app.include_router(admin.router)


@app.get("/api/health")
def health() -> dict:
    return {"ok": True}
