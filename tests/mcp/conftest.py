"""
Shared pytest fixtures for the out-of-process MCP test suite.

The tool, conformance and client tests share one session-scoped Echidna
campaign. Startup tests launch independent campaigns on their own ports.

The Echidna launch/wait logic was extracted from the original test_mcp.py
contributed by Dani Tradito (@datradito) in crytic/echidna#1509.
"""

import os
import subprocess
import time
from contextlib import contextmanager

import pytest

from _mcp_client import PROTOCOL_VERSION, handshake, rpc

MCP_PORT = int(os.environ.get("ECHIDNA_MCP_PORT", "8080"))
MCP_URL = f"http://127.0.0.1:{MCP_PORT}/mcp"
ECHIDNA_BIN = os.environ.get("ECHIDNA_BIN", "echidna")
CONTRACT = os.path.join(os.path.dirname(__file__), "contracts", "EchidnaMCPTest.sol")


def _server_ready(url) -> bool:
    """True once the MCP server answers a real `initialize` request."""
    try:
        resp = rpc(url, "initialize", {
            "protocolVersion": PROTOCOL_VERSION,
            "capabilities": {},
            "clientInfo": {"name": "readiness-probe", "version": "0"},
        }, id=0, protocol_version=None, timeout=2)
        return resp.status_code == 200 and "result" in resp.json()
    except Exception:
        return False


def _stop_campaign(proc):
    proc.terminate()
    try:
        return proc.communicate(timeout=5)
    except subprocess.TimeoutExpired:
        proc.kill()
        return proc.communicate()


def _wait_for_server(proc, url):
    # Wait (compiling the contract can take a while) for the server to accept a
    # real MCP initialize, not merely an open socket.
    deadline = time.monotonic() + 120
    while time.monotonic() < deadline:
        if proc.poll() is not None:
            out, err = proc.communicate()
            raise RuntimeError(f"Echidna exited early.\nstdout:\n{out}\nstderr:\n{err}")
        if _server_ready(url):
            return
        time.sleep(0.5)
    out, err = _stop_campaign(proc)
    raise RuntimeError(f"MCP server did not become ready at {url}.\nstdout:\n{out}\nstderr:\n{err}")


@pytest.fixture(scope="session")
def local_campaign():
    """Launch a local process for the shared campaign or individual startup tests."""
    env = os.environ.copy()
    env["PATH"] = os.path.expanduser("~/.local/bin") + os.pathsep + env.get("PATH", "")
    # Echidna shells out to solc/crytic-compile; an active VIRTUAL_ENV breaks that.
    env.pop("VIRTUAL_ENV", None)

    @contextmanager
    def launch(port, *options, wait_for_server=True):
        if os.environ.get("ECHIDNA_MCP_URL"):
            pytest.skip("This test needs a local Echidna binary")
        cmd = [
            ECHIDNA_BIN, CONTRACT, "--contract", "EchidnaMCPTest",
            "--server", str(port), "--format", "text", *options,
        ]
        proc = subprocess.Popen(
            cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True, env=env
        )
        try:
            if wait_for_server:
                _wait_for_server(proc, f"http://127.0.0.1:{port}/mcp")
            yield proc
        finally:
            if proc.poll() is None:
                _stop_campaign(proc)

    return launch


@pytest.fixture(scope="session")
def echidna_server(tmp_path_factory, local_campaign):
    """Start an Echidna campaign with the MCP server for the whole test session.

    If ECHIDNA_MCP_URL is set, use that already-running server instead of
    starting one (handy for pointing the suite at a live campaign or, in CI, a
    deliberately broken server to prove the conformance tests have teeth). The
    campaign is then someone else's, so tests that look at what it wrote to
    disk skip themselves.
    """
    external = os.environ.get("ECHIDNA_MCP_URL")
    if external:
        yield {"url": external, "local": False}
        return

    corpus_dir = tmp_path_factory.mktemp("corpus")

    with local_campaign(
        MCP_PORT, "--test-limit", "1000000000", "--corpus-dir", str(corpus_dir)
    ):
        yield {"url": MCP_URL, "local": True, "corpus_dir": str(corpus_dir)}


@pytest.fixture(scope="session")
def mcp_url(echidna_server):
    """The endpoint, with the handshake already done.

    Every test but the conformance ones is about what the campaign answers, not
    about how a session is established, and a real client has initialized
    before it asks anything.
    """
    handshake(echidna_server["url"])
    return echidna_server["url"]
