from __future__ import annotations

from contextlib import contextmanager
from datetime import datetime, timezone
from pathlib import Path
import csv
import hashlib
import json
import os
import shutil

from .bib import CuratorError


def digest(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(1024 * 1024), b""):
            h.update(block)
    return h.hexdigest()


def now() -> str:
    return datetime.now(timezone.utc).isoformat()


def atomic(path: Path, text: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    temporary = path.with_name(path.name + ".tmp")
    with temporary.open("w", encoding="utf-8", newline="") as stream:
        stream.write(text)
        stream.flush()
        os.fsync(stream.fileno())
    temporary.replace(path)


def json_write(path: Path, data) -> None:
    atomic(path, json.dumps(data, ensure_ascii=False, indent=2) + "\n")


def json_read(path: Path):
    return json.loads(path.read_text(encoding="utf-8-sig"))


def table(path: Path, rows: list[dict], fields: list[str]) -> None:
    import io
    stream = io.StringIO(newline="")
    writer = csv.DictWriter(stream, fieldnames=fields, extrasaction="ignore")
    writer.writeheader()
    writer.writerows(rows)
    atomic(path, "\ufeff" + stream.getvalue())


class Workspace:
    def __init__(self, project: Path, workdir: Path | None = None):
        self.project = project.resolve()
        self.root = (workdir if workdir and workdir.is_absolute() else self.project / (workdir or ".curadoria")).resolve()
        if self.root == self.project or not self.root.is_relative_to(self.project):
            raise CuratorError("A pasta de trabalho deve estar dentro do projeto")
        self.path = self.root / "estado.json"

    @contextmanager
    def lock(self):
        self.root.mkdir(parents=True, exist_ok=True)
        path = self.root / "operacao.lock"
        try:
            descriptor = os.open(path, os.O_CREAT | os.O_EXCL | os.O_WRONLY)
        except FileExistsError as exc:
            raise CuratorError(f"Outra operação está ativa, ou deixou um lock: {path}") from exc
        try:
            with os.fdopen(descriptor, "w") as stream:
                stream.write(str(os.getpid()))
            yield
        finally:
            path.unlink(missing_ok=True)

    def load(self) -> dict:
        if not self.path.exists():
            raise CuratorError("Execute 01-preparar antes desta etapa")
        state = json_read(self.path)
        if state.get("schema") != 1 or Path(state["project"]) != self.project:
            raise CuratorError("Estado incompatível ou pertencente a outro projeto")
        return state

    def save(self, state: dict, step: str, detail=None) -> None:
        state["revision"] = state.get("revision", 0) + 1
        state["updated"] = now()
        state.setdefault("events", []).append({"step": step, "at": now(), "detail": detail})
        json_write(self.path, state)

    def inside(self, path: Path) -> Path:
        path = path.resolve()
        if not path.is_relative_to(self.project) or path.is_relative_to(self.root):
            raise CuratorError(f"Entrada fora do projeto ou dentro da área de trabalho: {path}")
        return path


def apply_files(changes: dict[Path, bytes], expected: dict[Path, str], backup: Path) -> None:
    """Preflight global, backup e reversão das escritas desta operação se falhar."""
    for path in changes:
        if not path.is_file() or digest(path) != expected[path]:
            raise CuratorError(f"Arquivo mudou desde o planejamento: {path}")
    backup.mkdir(parents=True, exist_ok=False)
    index = []
    for n, path in enumerate(changes):
        target = backup / f"{n:04d}_{path.name}"
        shutil.copy2(path, target)
        index.append({"path": str(path), "backup": str(target), "sha256": expected[path]})
    json_write(backup / "manifesto.json", index)
    written = []
    try:
        for path, data in changes.items():
            # Reconfere imediatamente antes de cada alteração.
            if digest(path) != expected[path]:
                raise CuratorError(f"Arquivo alterado durante a aplicação: {path}")
            tmp = path.with_name(path.name + ".curadoria.tmp")
            tmp.write_bytes(data)
            tmp.replace(path)
            written.append(path)
    except Exception:
        for item in index:
            if Path(item["path"]) in written:
                shutil.copy2(item["backup"], item["path"])
        raise
