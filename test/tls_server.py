"""A server with https for test_tls.f90: tls_server.py FOLDER

Writes FOLDER/site.pem, a certificate for localhost that vouches for itself, and then FOLDER/port.
"""
import pathlib
import socket
import ssl
import subprocess
import sys
import threading

folder = pathlib.Path(sys.argv[1])
subprocess.run(["openssl", "req", "-x509", "-newkey", "ec", "-pkeyopt", "ec_paramgen_curve:P-256", "-nodes", "-days", "2",
                "-keyout", folder / "key.pem", "-out", folder / "site.pem", "-subj", "/CN=test", "-addext",
                "subjectAltName=DNS:localhost"], check=True, capture_output=True)
context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
context.load_cert_chain(folder / "site.pem", folder / "key.pem")
listener = socket.create_server(("127.0.0.1", 0))


def serve(connection):
    with context.wrap_socket(connection, server_side=True) as stream:
        lines = stream.makefile("rb")
        number = 0
        while target := lines.readline().split()[1:2]:
            host = b""
            while (line := lines.readline()) != b"\r\n":
                if line.lower().startswith(b"host:"):
                    host = line.split()[1]
            number += 1
            if target == [b"/large"]:
                body = b"0123456789" * 100000
            else:
                body = b"%d %s" % (number, host)
            if target[0] in (b"/end", b"/cut"):       # the end of the connection is the end of the answer
                stream.sendall(b"HTTP/1.1 200 OK\r\nConnection: close\r\n\r\n" + body)
                if target == [b"/end"]:
                    stream.unwrap()
                return
            stream.sendall(b"HTTP/1.1 200 OK\r\nContent-Length: %d\r\n\r\n" % len(body) + body)


def guarded(connection):
    try:
        serve(connection)
    except OSError:             # a client that refuses the certificate
        pass
    finally:
        connection.close()


(folder / "port.new").write_text(str(listener.getsockname()[1]))
(folder / "port.new").rename(folder / "port")
while True:
    threading.Thread(target=guarded, args=(listener.accept()[0],), daemon=True).start()
