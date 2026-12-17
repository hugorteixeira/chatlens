import hashlib
import json
import os
import re
import stat
import uuid
import zipfile
from pathlib import Path, PurePosixPath

from django.conf import settings
from rest_framework.exceptions import ValidationError


def path_for(key):
    root = settings.STORAGE_ROOT.resolve()
    path = (root / str(key)).resolve()
    if path == root or root not in path.parents:
        raise ValueError("Invalid private storage key")
    return path


def relative(path):
    return str(Path(path).resolve().relative_to(settings.STORAGE_ROOT.resolve()))


def atomic_json(path, value):
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True, mode=0o700)
    temp = path.with_name(path.name + "." + uuid.uuid4().hex + ".tmp")
    with temp.open("w", encoding="utf-8") as stream:
        os.chmod(temp, 0o600)
        json.dump(value, stream, ensure_ascii=False, default=str)
        stream.flush()
        os.fsync(stream.fileno())
    temp.replace(path)
    directory = os.open(path.parent, os.O_RDONLY | os.O_DIRECTORY)
    try:
        os.fsync(directory)
    finally:
        os.close(directory)


def sha256(path):
    with Path(path).open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def validate_archive(path):
    try:
        with zipfile.ZipFile(path) as archive:
            entries = archive.infolist()
            if not entries or len(entries) > settings.MAX_ZIP_ENTRIES:
                raise ValidationError("O ZIP está vazio ou possui arquivos demais.")
            seen, total, candidates = set(), 0, []
            for info in entries:
                name = info.filename
                parts = PurePosixPath(name).parts
                mode = info.external_attr >> 16
                if (
                    "\\" in name
                    or "\x00" in name
                    or name.startswith("/")
                    or re.match(r"^[A-Za-z]:", name)
                    or ".." in parts
                    or not parts
                    or stat.S_ISLNK(mode)
                    or stat.S_IFMT(mode) not in (0, stat.S_IFREG, stat.S_IFDIR)
                    or name.casefold() in seen
                    or info.flag_bits & 1
                ):
                    raise ValidationError(
                        "O ZIP contém caminhos, links ou entradas não permitidas."
                    )
                seen.add(name.casefold())
                total += info.file_size
                if total > settings.MAX_EXPANDED_BYTES or (
                    info.file_size > 1024 * 1024
                    and info.file_size > max(1, info.compress_size) * 200
                ):
                    raise ValidationError(
                        "O ZIP excede o limite de tamanho descompactado ou compressão."
                    )
                # Fully stream every entry to validate CRC and actual decompressed size.
                head, actual = bytearray(), 0
                with archive.open(info) as member:
                    while chunk := member.read(1024 * 1024):
                        actual += len(chunk)
                        if actual > info.file_size or actual > settings.MAX_EXPANDED_BYTES:
                            raise ValidationError("Tamanho descompactado inconsistente.")
                        if len(head) < 128 * 1024 and name.lower().endswith(".txt"):
                            head.extend(chunk[: 128 * 1024 - len(head)])
                if name.lower().endswith(".txt") and not name.startswith("__MACOSX/"):
                    text = head.decode("utf-8", errors="replace")
                    matches = len(
                        re.findall(r"(?m)^\[?\d{1,2}[/.-]\d{1,2}[/.-]\d{2,4}.*\d{1,2}:\d{2}", text)
                    )
                    if matches:
                        candidates.append(
                            {"path": name, "lines_detected": matches, "bytes": info.file_size}
                        )
            if not candidates:
                raise ValidationError(
                    "Nenhuma conversa Android reconhecida neste ZIP. Exporte a conversa com arquivo TXT."
                )
            return {"files": len(entries), "expanded_bytes": total, "candidates": candidates}
    except (zipfile.BadZipFile, NotImplementedError, RuntimeError, OSError) as exc:
        raise ValidationError("Não foi possível validar este ZIP.") from exc


def save_upload(uploaded, workspace):
    if uploaded.size > settings.MAX_UPLOAD_BYTES or not uploaded.name.lower().endswith(".zip"):
        raise ValidationError("Envie um arquivo ZIP dentro do limite de upload.")
    key = f"{workspace.id}/uploads/{uuid.uuid4()}/source.zip"
    path = path_for(key)
    path.parent.mkdir(parents=True, mode=0o700)
    size = 0
    try:
        with path.open("xb") as stream:
            os.chmod(path, 0o600)
            for chunk in uploaded.chunks():
                size += len(chunk)
                if size > settings.MAX_UPLOAD_BYTES:
                    raise ValidationError("Arquivo maior que o limite de upload.")
                stream.write(chunk)
        manifest = validate_archive(path)
        return key, sha256(path), size, manifest
    except Exception:
        path.unlink(missing_ok=True)
        raise


def stage_archive(source, destination, selected):
    # The R importer sees exactly the explicitly selected transcript candidate.
    with (
        zipfile.ZipFile(source) as incoming,
        zipfile.ZipFile(destination, "w", compression=zipfile.ZIP_DEFLATED) as outgoing,
    ):
        for entry in incoming.infolist():
            if entry.is_dir() or (
                entry.filename.lower().endswith(".txt") and entry.filename != selected
            ):
                continue
            with incoming.open(entry) as reader, outgoing.open(entry.filename, "w") as writer:
                while chunk := reader.read(1024 * 1024):
                    writer.write(chunk)
