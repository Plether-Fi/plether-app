#!/usr/bin/env python3
"""Configure resilient signed Ubuntu APT mirrors and IPv4 network settings for CI."""

from __future__ import annotations

import http.client
import re
import socket
import ssl
from pathlib import Path
from typing import Callable, Iterable
from urllib.parse import urlparse

CANDIDATE_MIRRORS: tuple[str, ...] = (
    "http://azure.archive.ubuntu.com/ubuntu",
    "https://mirrors.edge.kernel.org/ubuntu",
    "https://archive.ubuntu.com/ubuntu",
)

MIRROR_PATTERN = re.compile(
    r"https?://(?:(?:azure\.archive|archive|security)\.ubuntu\.com|mirrors\.edge\.kernel\.org)/ubuntu(?=/|\s|$)"
)

APT_NETWORK_CONF = """Acquire::ForceIPv4 "true";
Acquire::By-Hash "yes";
Acquire::Retries "3";
Acquire::http::Timeout "15";
Acquire::https::Timeout "15";
"""


def detect_codename(os_release: Path = Path("/etc/os-release")) -> str:
    if os_release.is_file():
        for line in os_release.read_text().splitlines():
            if line.startswith("VERSION_CODENAME="):
                value = line.split("=", 1)[1].strip().strip('"').strip("'")
                if value:
                    return value
    return "noble"


def probe_mirror_ipv4(mirror: str, codename: str, timeout: float = 3.0) -> bool:
    """Return True if the mirror serves dists/<codename>/InRelease over IPv4 quickly."""
    parsed = urlparse(mirror)
    host = parsed.hostname
    if not host:
        return False
    is_https = parsed.scheme == "https"
    port = parsed.port or (443 if is_https else 80)
    path = f"{parsed.path.rstrip('/')}/dists/{codename}/InRelease"
    try:
        infos = socket.getaddrinfo(host, port, socket.AF_INET, socket.SOCK_STREAM)
        if not infos:
            return False
        ipv4 = infos[0][4][0]
        raw_sock = socket.create_connection((ipv4, port), timeout=timeout)
        try:
            sock: socket.socket = (
                ssl.create_default_context().wrap_socket(raw_sock, server_hostname=host)
                if is_https
                else raw_sock
            )
            conn = (
                http.client.HTTPSConnection(host, port, timeout=timeout)
                if is_https
                else http.client.HTTPConnection(host, port, timeout=timeout)
            )
            conn.sock = sock
            conn.request("HEAD", path, headers={"Host": host, "User-Agent": "plether-ci-apt-probe"})
            resp = conn.getresponse()
            return 200 <= resp.status < 400
        finally:
            raw_sock.close()
    except OSError:
        return False


def rank_mirrors(
    candidates: Iterable[str] = CANDIDATE_MIRRORS,
    codename: str = "noble",
    probe: Callable[[str, str], bool] = probe_mirror_ipv4,
) -> list[str]:
    """Order candidate mirrors with reachable IPv4 mirrors first, preserving preference order."""
    ordered = list(dict.fromkeys(candidates))
    healthy: list[str] = []
    unhealthy: list[str] = []
    for mirror in ordered:
        if probe(mirror, codename):
            healthy.append(mirror)
        else:
            unhealthy.append(mirror)
    return healthy + unhealthy


def configure(
    root: Path = Path("/etc/apt"),
    codename: str | None = None,
    probe: Callable[[str, str], bool] = probe_mirror_ipv4,
) -> list[str]:
    resolved_codename = codename or detect_codename()
    ranked = rank_mirrors(CANDIDATE_MIRRORS, resolved_codename, probe)
    primary = ranked[0]

    conf_dir = root / "apt.conf.d"
    conf_dir.mkdir(parents=True, exist_ok=True)
    network_conf = conf_dir / "99ci-network"
    network_conf.write_text(APT_NETWORK_CONF)
    print(f"Wrote APT IPv4/retry configuration to {network_conf}")

    files = [root / "sources.list", *root.glob("*mirrors.txt")]
    sources_dir = root / "sources.list.d"
    if sources_dir.is_dir():
        files += list(sources_dir.glob("*.list"))
        files += list(sources_dir.glob("*.sources"))

    for path in files:
        if not path.is_file():
            continue
        original = path.read_text()
        if path.name.endswith("mirrors.txt"):
            if MIRROR_PATTERN.search(original):
                updated = "\n".join(ranked) + "\n"
            else:
                updated = original
        else:
            updated = MIRROR_PATTERN.sub(primary, original)
        if updated != original:
            # Keep suites, components, Signed-By and all apt verification settings.
            path.write_text(updated)
            print(f"Updated Ubuntu mirror in {path} -> primary {primary}")

    return ranked


if __name__ == "__main__":
    configure(Path("/etc/apt"))
