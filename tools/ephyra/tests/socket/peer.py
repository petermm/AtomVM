"""Loopback TLS echo peer. Discard the key as soon as OpenSSL has loaded it."""

import select
import socket
import ssl
import subprocess
import sys
import tempfile

strict = "--strict" in sys.argv[1:]
errors = []

context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
with tempfile.TemporaryDirectory() as directory:
    subprocess.run(
        ["openssl", "req", "-x509", "-newkey", "ec", "-pkeyopt", "ec_paramgen_curve:P-256",
         "-nodes", "-subj", "/CN=localhost", "-keyout", "key.pem", "-out", "cert.pem"],
        cwd=directory, check=True,
    )
    context.load_cert_chain(directory + "/cert.pem", directory + "/key.pem")

with socket.socket() as listener:
    listener.bind(("127.0.0.1", 0))
    listener.listen()
    print(listener.getsockname()[1], flush=True)
    # The pipe closes even if a sanitizer aborts the test process.
    while sys.stdin not in select.select([sys.stdin, listener], [], [])[0]:
        conn, _ = listener.accept()
        with conn:
            conn.settimeout(5)
            try:
                with context.wrap_socket(conn, server_side=True) as tls:
                    while data := tls.recv(16384):
                        tls.sendall(data)
            except OSError as exc:
                if strict:
                    print(f"TLS peer error: {exc!r}", file=sys.stderr, flush=True)
                    errors.append(exc)
                continue

if errors:
    sys.exit(1)
