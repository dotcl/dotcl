// test/ci/serve-dir.mjs DIR [PORT] [HOST] -- serve the files under DIR over HTTP, GET only.
//
// What the playground job needs from a static server: the AppBundle directory on
// 127.0.0.1:8080 with the right content type for .wasm and .js. Not a general
// server: no index page, no ranges, no listing.
import http from "node:http";
import fs from "node:fs";
import path from "node:path";

const root = path.resolve(process.argv[2] ?? ".");
const port = Number(process.argv[3] ?? 8080);
const host = process.argv[4] ?? "127.0.0.1";
const types = {
  ".html": "text/html", ".htm": "text/html", ".js": "text/javascript", ".mjs": "text/javascript",
  ".css": "text/css", ".json": "application/json", ".wasm": "application/wasm",
  ".svg": "image/svg+xml", ".png": "image/png", ".ico": "image/x-icon", ".txt": "text/plain",
  ".map": "application/json", ".dll": "application/x-msdownload",
};

http.createServer((req, res) => {
  let rel;
  try { rel = decodeURIComponent(new URL(req.url, "http://x").pathname); }
  catch { res.writeHead(400).end(); return; }
  const file = path.join(root, rel);
  if (file !== root && !file.startsWith(root + path.sep)) { res.writeHead(404).end(); return; }
  fs.stat(file, (err, st) => {
    if (err || !st.isFile()) { res.writeHead(404).end("not found"); return; }
    res.writeHead(200, {
      "Content-Type": types[path.extname(file).toLowerCase()] ?? "application/octet-stream",
      "Content-Length": st.size,
    });
    if (req.method === "HEAD") { res.end(); return; }
    fs.createReadStream(file).pipe(res);
  });
}).listen(port, host);
