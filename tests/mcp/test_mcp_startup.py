"""CLI and server lifecycle checks that require independent local campaigns."""

import json
import socket

import pytest

from _mcp_client import call_tool, eventually, handshake


@pytest.mark.parametrize("port", [-1, 0, 65536, 65537])
def test_invalid_port(local_campaign, port):
    with local_campaign(port, "--test-limit", "1", wait_for_server=False) as proc:
        _, err = proc.communicate(timeout=30)
        assert proc.returncode != 0
        assert "MCP server port must be between 1 and 65535" in err


def test_port_in_use_fails_before_workers_start(local_campaign):
    with socket.socket() as listener:
        listener.bind(("127.0.0.1", 0))
        listener.listen()
        port = listener.getsockname()[1]
        with local_campaign(
            port, "--test-limit", "1", "--disable-slither", wait_for_server=False
        ) as proc:
            out, err = proc.communicate(timeout=120)
            assert proc.returncode != 0
            assert f"MCP server on 127.0.0.1:{port}" in err
            assert "Starting FuzzerAgent" not in out
            assert "MCP server listening" not in out


def test_status_clock_without_new_coverage(local_campaign, unused_tcp_port, tmp_path):
    # Disable collection so no coverage event can initialize or reset the clock.
    config = tmp_path / "no-coverage.yaml"
    config.write_text("coverage: false\n")
    with local_campaign(
        unused_tcp_port, "--config", str(config), "--workers", "1",
        "--test-limit", "1000000000", "--disable-slither",
    ):
        url = f"http://127.0.0.1:{unused_tcp_port}/mcp"
        handshake(url)

        def elapsed():
            report = json.loads(call_tool(url, "status"))
            assert report["recent_covered_functions"] == []
            return report["time_since_last_coverage_sec"]

        first = elapsed()
        assert isinstance(first, int) and first >= 0
        assert eventually(lambda: elapsed() > first, timeout=5)
