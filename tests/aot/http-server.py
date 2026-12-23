# A test server: python3 http-server.py PORTFILE [CERTIFICATE KEY]
import base64, os, ssl, sys, time, threading, http.server, socketserver
go = threading.Event()
class H(http.server.BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"
    def log_message(self, *a): pass
    def reply(self, status, body=b"", headers=()):
        self.send_response(status)
        for k, v in headers: self.send_header(k, v)
        self.send_header("Content-Length", str(len(body))); self.end_headers()
        if self.command != "HEAD": self.wfile.write(body)
    def body(self):
        if self.headers.get("Transfer-Encoding") == "chunked":
            out = b""
            while True:
                n = int(self.rfile.readline(), 16); d = self.rfile.read(n); self.rfile.readline()
                if n == 0: return out
                out += d
        return self.rfile.read(int(self.headers.get("Content-Length", 0)))
    def file(self, name):
        name = os.path.join(os.environ["REPOSITORY"], name)
        if os.path.exists(name): self.reply(200, open(name, "rb").read())
        else: self.reply(404)
    def do(self):
        p = self.path; b = self.body()
        if p == "/hello": self.reply(200, "héllo".encode(), [("Content-Type", "text/plain; charset=utf-8"), ("X-A", "1"), ("X-A", "2"), ("Last-Modified", "Tue, 15 Nov 1994 12:45:26 GMT")])
        elif p.startswith("/echo"): self.reply(200, ("%s %s %s %s|" % (self.command, p, self.headers.get("X-T"), self.headers.get("Authorization"))).encode() + b)
        elif p == "/port": self.reply(200, str(self.client_address[1]).encode())
        elif p == "/chunked":
            self.send_response(200); self.send_header("Transfer-Encoding", "chunked"); self.end_headers()
            for x in (b"one", b"two" * 5000, b"three"): self.wfile.write(b"%x;e=1\r\n%s\r\n" % (len(x), x))
            self.wfile.write(b"0\r\nTrailer: 1\r\n\r\n")
        elif p == "/events":
            self.send_response(200); self.send_header("Transfer-Encoding", "chunked"); self.end_headers()
            go.clear(); self.wfile.write(b"2\r\n0\n\r\n"); self.wfile.flush(); go.wait(20)
            for i in (1, 2): self.wfile.write(b"2\r\n%d\n\r\n" % i)
            self.wfile.write(b"0\r\n\r\n")
        elif p == "/go": go.set(); self.reply(200)
        elif p == "/until-close":
            self.close_connection = True; self.send_response(200); self.send_header("Connection", "close"); self.end_headers(); self.wfile.write(b"to the end")
        elif p == "/short":
            self.close_connection = True; self.send_response(200); self.send_header("Content-Length", "100"); self.end_headers(); self.wfile.write(b"short")
        elif p == "/close-after":
            self.reply(200, b"x"); self.close_connection = True
        elif p == "/cookies": self.reply(302, b"", [("Location", "/cookie"), ("Set-Cookie", "a=1; Path=/"), ("Set-Cookie", "b=2; Path=/none"), ("Set-Cookie", "c=\"3\"; HttpOnly")])
        elif p == "/cookie": self.reply(200, str(self.headers.get("Cookie")).encode())
        elif p == "/moved": self.reply(302, b"", [("Location", "echo/moved")])
        elif p == "/loop": self.reply(302, b"", [("Location", "/loop")])
        elif p == "/307": self.reply(307, b"", [("Location", "/echo")])
        elif p == "/elsewhere": self.reply(302, b"", [("Location", "http://localhost:%d/echo" % self.server.server_address[1])])
        elif p == "/slow": time.sleep(2); self.reply(200, b"slow")
        # A Maven repository for one user, whose jars are on another server, which must not see the password.
        elif p.startswith("/locked/"):
            if self.headers.get("Authorization") != "Basic " + base64.b64encode("jo:pä ss".encode()).decode(): self.reply(401)
            elif p.endswith(".jar"): self.reply(302, b"", [("Location", open(os.environ["OTHER_PORT_FILE"]).read().join(["https://localhost:", "/open/"]) + p[8:])])
            else: self.file(p[8:])
        elif p.startswith("/open/"): self.reply(400) if self.headers.get("Authorization") else self.file(p[6:])
        elif p == "/204": self.send_response(204); self.end_headers()
        elif p == "/500": self.reply(500, b"broken")
        else: self.reply(404, b"nothing here")
    do_GET = do_POST = do_PUT = do_DELETE = do_HEAD = do_PATCH = do
class S(socketserver.ThreadingMixIn, http.server.HTTPServer):
    daemon_threads = True
    def handle_error(self, *a): pass  # Clients leave early on purpose.
s = S(("127.0.0.1", 0), H)
if len(sys.argv) > 2:
    context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER); context.load_cert_chain(sys.argv[2], sys.argv[3])
    s.socket = context.wrap_socket(s.socket, server_side=True)
open(sys.argv[1], "w").write(str(s.server_address[1]))
s.serve_forever()
