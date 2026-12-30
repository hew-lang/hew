"""A loopback TLS peer that sends each connection 4 MiB in full records.

It uses ephemeral local test certificates and prints its port as two bytes.
"""

from pathlib import Path
import socket
import subprocess
import tempfile
import ssl
import sys

certificates = tempfile.TemporaryDirectory()
certificate_root = Path(certificates.name)


def openssl(*arguments):
    subprocess.run(
        ["openssl", *arguments],
        cwd=certificate_root,
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.PIPE,
        timeout=15,
    )


openssl(
    "req",
    "-x509",
    "-newkey",
    "rsa:2048",
    "-nodes",
    "-days",
    "1",
    "-keyout",
    "ca.key",
    "-out",
    "ca.pem",
    "-subj",
    "/CN=Hew TLS test CA",
)
openssl(
    "req",
    "-newkey",
    "rsa:2048",
    "-nodes",
    "-keyout",
    "server.key",
    "-out",
    "server.csr",
    "-subj",
    "/CN=localhost",
)
(certificate_root / "server.ext").write_text(
    "subjectAltName=DNS:localhost\nbasicConstraints=CA:FALSE\n"
)
openssl(
    "x509",
    "-req",
    "-in",
    "server.csr",
    "-CA",
    "ca.pem",
    "-CAkey",
    "ca.key",
    "-CAcreateserial",
    "-out",
    "server.pem",
    "-days",
    "1",
    "-extfile",
    "server.ext",
)
Path("ca.pem").write_bytes((certificate_root / "ca.pem").read_bytes())
context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
context.load_cert_chain(
    certificate_root / "server.pem", certificate_root / "server.key"
)
# Each 64 KiB write leaves as four full 16 KiB TLS records.
payload = b"a" * 65536
with socket.socket() as listener:
    listener.bind(("127.0.0.1", 0))
    listener.listen()
    listener.settimeout(30)
    sys.stdout.buffer.write(listener.getsockname()[1].to_bytes(2, "big"))
    sys.stdout.buffer.flush()
    for _ in range(int(sys.argv[1])):
        connection, _ = listener.accept()
        connection.settimeout(30)
        try:
            with context.wrap_socket(connection, server_side=True) as peer:
                for _ in range(64):
                    peer.sendall(payload)
                peer.unwrap()
        except (OSError, ssl.SSLError):
            # A reader that traps drops its connection mid-stream.
            pass
