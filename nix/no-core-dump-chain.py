# A chain service for the no-core-dump test that stops answering once a
# program has opened its vault. `send` asks which network the service
# serves before it opens the vault, and for the wallet's outputs after it:
# the first question is answered, every other request is noted in the file
# given and held open, so the program waits there with its key in memory.

import http.server
import sys
import time

PORT = int(sys.argv[1])
HELD = sys.argv[2]
NETWORK = b'[{"networkmagic":"42"}]'


class Handler(http.server.BaseHTTPRequestHandler):
    def answer(self) -> None:
        if self.path.endswith("/genesis"):
            self.send_response(200)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(NETWORK)))
            self.end_headers()
            self.wfile.write(NETWORK)
            return
        with open(HELD, "a") as held:
            held.write(self.path + "\n")
        time.sleep(3600)

    do_GET = answer
    do_POST = answer


http.server.ThreadingHTTPServer(("127.0.0.1", PORT), Handler).serve_forever()
