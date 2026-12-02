#!/usr/bin/env python3
"""Evaluate forms in an application run by `bin/clairn-ui run --swank PORT`
(bin/clairn-ui eval [--port PORT] FORM): a small client of Swank.  The forms
are read in the package of the application's entry point; the window waits
while they run and is rendered again after.  Prints the values, or the error
(exit status 1)."""
import socket, sys

def send(sock, text):
    data = text.encode("utf-8")
    sock.sendall(b"%06x" % len(data) + data)

def recv(sock):
    def exactly(n):
        data = b""
        while len(data) < n:
            chunk = sock.recv(n - len(data))
            if not chunk:
                raise EOFError("the application closed the connection")
            data += chunk
        return data
    return exactly(int(exactly(6), 16)).decode("utf-8")

def lisp_string(text):
    return '"' + text.replace("\\", "\\\\").replace('"', '\\"') + '"'

port, form = int(sys.argv[1]), sys.argv[2]
try:
    s = socket.create_connection(("127.0.0.1", port))
except OSError as e:
    sys.exit("clairn-ui eval: no application on port %d (clairn-ui run --swank %d): %s" % (port, port, e))
request = "(clairn-ui/dev:eval-string %s)" % lisp_string(form)
send(s, '(:emacs-rex (swank:eval-and-grab-output %s) "COMMON-LISP-USER" t 1)' % lisp_string(request))
status = 0
while True:
    msg = recv(s)
    if msg.startswith("(:return"):
        if status == 0:
            # (:return (:ok ("output" "value-string")) 1)
            import re
            m = re.match(r'\(:return \(:ok \("((?:[^"\\]|\\.)*)" "((?:[^"\\]|\\.)*)"\)\)', msg, re.S)
            if m:
                unq = lambda t: re.sub(r'\\(.)', r'\1', t)
                out, value = unq(m.group(1)), unq(m.group(2))
                if out:
                    sys.stdout.write(out if out.endswith("\n") else out + "\n")
                # (the value is the string EVAL-STRING returned, printed)
                if value.startswith('"') and value.endswith('"'):
                    value = unq(value[1:-1])
                print(value)
            else:
                print(msg)
        break
    if msg.startswith("(:debug "):
        # (:debug thread level (condition type extras) restarts frames conts)
        import re
        m = re.match(r'\(:debug \d+ \d+ \("((?:[^"\\]|\\.)*)"', msg, re.S)
        sys.stderr.write("clairn-ui eval: error: %s\n" % (m.group(1) if m else msg[:400]))
        status = 1
        thread = msg.split()[1]
        send(s, '(:emacs-rex (swank:throw-to-toplevel) "COMMON-LISP-USER" %s 2)' % thread)
sys.exit(status)
