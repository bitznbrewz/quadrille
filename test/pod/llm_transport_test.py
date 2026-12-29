"""Exercise OCaml and Python model clients against only loopback HTTP(S) fixtures."""

import contextlib
import http.server
import io
import json
import os
from pathlib import Path
import socketserver
import ssl
import subprocess
import sys
import tempfile
import threading
import unittest
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "tools"))
import compile_catalog as compiler

PROBE = Path(__file__).resolve().parents[2] / "_build/default/test/pod/llm_transport_probe.exe"
DUMMY = "q" * 32


class Handler(http.server.BaseHTTPRequestHandler):
    def handle(self):
        try:
            super().handle()
        except ConnectionResetError:
            # A client may reject the identity after completing the handshake.
            pass

    def log_message(self, *_args):
        pass

    def do_POST(self):
        self.rfile.read(int(self.headers["Content-Length"]))
        self.server.requests.append((self.path, self.headers.get("Authorization")))
        data = json.dumps({"choices": [{"message": {"content": '{"abilities":[]}'}}]}).encode()
        self.send_response(self.server.status)
        if self.server.status == 307:
            self.send_header("Location", f"http://127.0.0.1:{self.server.server_port}/other")
        if self.server.status != 200:
            data = DUMMY.encode()
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)


class LoopbackHTTPServer(http.server.ThreadingHTTPServer):
    def server_bind(self):
        # Skip HTTPServer's socket.getfqdn("127.0.0.1") reverse-DNS lookup,
        # which can stall ~35s on macOS without affecting loopback binding.
        socketserver.TCPServer.server_bind(self)
        host, port = self.server_address[:2]
        self.server_name = host
        self.server_port = port


@contextlib.contextmanager
def serve(tls=None, status=200):
    with LoopbackHTTPServer(("127.0.0.1", 0), Handler) as server:
        if tls:
            server.socket = tls.wrap_socket(server.socket, server_side=True)
        server.requests = []
        server.status = status
        thread = threading.Thread(target=server.serve_forever, args=(0.02,), daemon=True)
        thread.start()
        try:
            yield server
        finally:
            server.shutdown()
            thread.join()


def classify(url, key=None):
    return compiler.classify_with_llm(
        {"name": "Test"}, base_url=url, model="test", api_key=key,
        timeout=5, max_tokens=256, reasoning_effort=None,
    )


class TransportTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        temp = tempfile.TemporaryDirectory()
        cls.addClassCleanup(temp.cleanup)
        root = Path(temp.name)
        cls.cert = root / "test.crt"
        key = root / "test.key"
        # A throwaway local trust anchor for localhost only, never an IP SAN.
        config = root / "openssl.cnf"
        config.write_text("""[req]
prompt = no
distinguished_name = dn
x509_extensions = extensions
[dn]
CN = localhost
[extensions]
basicConstraints = critical,CA:TRUE
subjectKeyIdentifier = hash
authorityKeyIdentifier = keyid:always
keyUsage = critical,digitalSignature,keyCertSign,keyEncipherment
subjectAltName = DNS:localhost
""")
        subprocess.run([
            "openssl", "req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
            "-keyout", key, "-out", cls.cert, "-config", config,
        ], check=True, stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)
        cls.tls = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        cls.tls.load_cert_chain(cls.cert, key)

    def ocaml(self, server, host="localhost"):
        result = subprocess.run(
            [PROBE, "ip" if host == "127.0.0.1" else "dns", str(server.server_port)],
            text=True, capture_output=True, check=True, timeout=10,
        )
        self.assertNotIn(DUMMY, result.stdout + result.stderr)
        return result.stdout.strip()

    def trust(self, trusted=True):
        return mock.patch.dict(os.environ, {
            "SSL_CERT_FILE": str(self.cert if trusted else self.cert.with_suffix(".absent")),
            "SSL_CERT_DIR": str(self.cert.parent),
        })

    def test_verified_tls_for_both_clients(self):
        with serve(self.tls) as server, self.trust():
            self.assertEqual("ok", self.ocaml(server))
            self.assertEqual(([], 0), classify(f"https://localhost:{server.server_port}/v1", DUMMY))
            self.assertEqual(server.requests, [("/v1/chat/completions", "Bearer " + DUMMY)] * 2)

    def test_chain_and_identity_fail_before_any_http_request(self):
        for trusted, host in [(False, "localhost"), (True, "127.0.0.1")]:
            with self.subTest(trusted=trusted), serve(self.tls) as server, self.trust(trusted):
                self.assertIn("verification failed", self.ocaml(server, host))
                with self.assertRaisesRegex(ValueError, "verification failed"):
                    classify(f"https://{host}:{server.server_port}/v1", DUMMY)
                self.assertEqual(server.requests, [])

    def test_no_redirects_or_error_body_disclosure(self):
        with serve(self.tls, 307) as server, self.trust():
            self.assertIn("HTTP 307", self.ocaml(server))
            with self.assertRaisesRegex(ValueError, "^Model returned HTTP 307$"):
                classify(f"https://localhost:{server.server_port}/v1", DUMMY)
            self.assertEqual(len(server.requests), 2)

    def test_keyless_local_http_and_no_fallback_from_tls(self):
        with serve() as server:
            url = f"http://localhost:{server.server_port}/v1"
            with self.assertRaisesRegex(ValueError, "HTTPS"):
                classify(url, DUMMY)
            self.assertIn("verification failed", self.ocaml(server))
            self.assertEqual(server.requests, [])
            self.assertEqual(([], 0), classify(url))
            self.assertEqual(server.requests, [("/v1/chat/completions", None)])

    def test_python_url_and_header_validation(self):
        for url in [
            "http://192.0.2.1/v1", "http://localhost.example/v1", "http://127.0.0.1@example.com",
            "http://127.0.0.1:0", "file:///v1", "https://user:pass@example.com", "https://example.com/#part",
            "https://example.com?key=value", "http://127.0.0.1\\r\\n", "https://example.com:99999",
        ]:
            with self.subTest(url=url), self.assertRaises(ValueError):
                compiler.model_endpoint(url, None)
        with self.assertRaises(ValueError):
            compiler.model_endpoint("https://models.example.com/v1", "invalid\\r\\nkey")

    def test_key_cli_fails_early_and_never_echoes_inline_or_environment_values(self):
        for flags in [["--api-key-env", "TEST_MODEL_KEY"], ["--api-key", DUMMY], ["--api-key=" + DUMMY]]:
            error = io.StringIO()
            with mock.patch.object(sys, "argv", ["compile_catalog", "--benchmark", *flags]), \
                    mock.patch.dict(os.environ, TEST_MODEL_KEY=DUMMY), \
                    contextlib.redirect_stderr(error), self.assertRaises(SystemExit) as exit_code:
                compiler.main()
            self.assertEqual(exit_code.exception.code, 2)
            self.assertNotIn(DUMMY, error.getvalue())

    def test_cli_only_reads_an_explicitly_named_key_for_https(self):
        for flags, expected in [([], None), (["--api-key-env", "TEST_MODEL_KEY"], DUMMY)]:
            argv = ["compile_catalog", "--benchmark", "--base-url", "https://models.example.com/v1", *flags]
            with mock.patch.object(sys, "argv", argv), \
                    mock.patch.dict(os.environ, TEST_MODEL_KEY=DUMMY, OPENAI_API_KEY=DUMMY), \
                    mock.patch.object(compiler, "run_benchmark", return_value=0) as benchmark:
                self.assertEqual(compiler.main(), 0)
                self.assertEqual(benchmark.call_args.args[0].api_key, expected)


if __name__ == "__main__":
    if len(sys.argv) > 1 and sys.argv[1].endswith("llm_transport_probe.exe"):
        PROBE = Path(sys.argv.pop(1)).resolve()
    unittest.main()
