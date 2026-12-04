"""Runtime configuration, read from environment variables (or web/api/.env)."""

from pydantic_settings import BaseSettings, SettingsConfigDict


class Settings(BaseSettings):
    model_config = SettingsConfigDict(env_file=".env", env_prefix="KPD_", extra="ignore")

    # Full libpq URL. Production uses the local socket, e.g.
    #   postgresql:///kypolitics?host=/var/run/postgresql&user=shiny_app
    # Leave unset in dev to use the SSH tunnel + the R keyring entry (see db.py).
    database_url: str | None = None

    # Dev fallback (mirrors inst/golem-config.yml "dev")
    db_name: str = "kypolitics"
    db_host: str = "127.0.0.1"
    db_port: int = 5433
    keyring_service: str = "kypolitics_db"
    keyring_user: str = "kypolitics_dev"

    # Origins allowed to call the API (the SvelteKit dev server in development)
    cors_origins: list[str] = ["http://localhost:5173", "http://127.0.0.1:5173"]


settings = Settings()
