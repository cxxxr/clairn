"""Regression tests for scripts/clairn-code-map."""
import base64
import gzip
import json
import lzma
from pathlib import Path
import runpy
import tempfile
import unittest

tool = runpy.run_path(str(Path(__file__).resolve().parents[1] / "scripts/clairn-code-map"))
prepare = tool["prepare"]
tag = tool["DATA"]


class MapTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.source = Path(temp.name) / "source.html"
        self.out = Path(temp.name) / "out.html"

    def expand(self, data, viewer=b""):
        encoded = base64.b64encode(gzip.compress(json.dumps(data).encode()))
        source = (b'<meta name="code-map-data" content="9">' + tag +
                  b'{"codeMapGzip":"' + encoded + b'"}</script>' + viewer)
        self.source.write_bytes(source)
        prepare(self.source, self.out)
        self.assertEqual(self.source.read_bytes(), source)
        block, tail = self.out.read_bytes().split(tag)[1].split(b"</script>", 1)
        self.assertNotIn(b"<", block)
        return json.loads(block), tail

    def test_repository(self):
        line = "日本語 </script><script> bytesOfBase642(embedded)"
        wasm = b"\0asm\x01\0\0\0"
        module = base64.b64encode(lzma.compress(wasm))
        viewer = (b'function bytesOfBase64(text){}\n  var embedded = "' + module +
                  b'";\nbytesOfBase642(embedded);bytesOfBase642(embedded);')
        data, tail = self.expand({"mode": "repo", "files": [{"rows": [], "lines": [line, ""]}]}, viewer)
        self.assertEqual(data["files"], [{"rows": [["c", None, 1, line], ["c", None, 2, ""]]}])
        self.assertEqual(tail, viewer.replace(module, base64.b64encode(wasm)).replace(
            b"bytesOfBase642(embedded)", b"bytesOfBase64(embedded)"))

    def test_diff(self):
        data = {"files": [{"rows": [["-", 1, None, "</script>"]]}]}
        self.assertEqual(self.expand(data, b"other loader"), (data, b"other loader"))
        with self.assertRaises(FileExistsError):
            prepare(self.source, self.source)

    def test_invalid_gzip_payload_type(self):
        for payload in (None, 1, [], {}):
            with self.subTest(payload=payload):
                block = json.dumps({"codeMapGzip": payload}).encode()
                self.source.write_bytes(b'<meta name="code-map-data" content="9">' +
                                        tag + block + b"</script>")
                with self.assertRaisesRegex(ValueError, "gzip-packed"):
                    prepare(self.source, self.out)
                self.assertFalse(self.out.exists())

    def test_unknown_format(self):
        self.source.write_bytes(b"<html></html>")
        with self.assertRaises(ValueError):
            prepare(self.source, self.out)
        self.assertFalse(self.out.exists())


if __name__ == "__main__":
    unittest.main()
