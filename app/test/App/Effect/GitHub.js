import { createServer } from "node:http";

export const startGitHub = () => new Promise((resolve, reject) => {
  const requests = [];
  let retry = true;
  const server = createServer((req, res) => {
    requests.push(req.url);
    res.setHeader("Content-Type", "application/json");
    const url = new URL(req.url, `http://${req.headers.host}`);
    const tag = name => [{ name, commit: { sha: "abc", url: "https://example.org/abc" } }];
    if (url.pathname.endsWith("/tags")) {
      if (!url.searchParams.has("page")) {
        url.searchParams.set("page", "2");
        res.setHeader("Link", `<${url}>; rel="next"`);
        res.end(JSON.stringify(tag("v2")));
      } else if (retry) {
        retry = false;
        res.writeHead(503).end('{}');
      } else res.end(JSON.stringify(tag("v1")));
    } else if (url.pathname.endsWith("/git/ref/tags/v1")) {
      res.end(JSON.stringify({ object: { sha: "abc" } }));
    } else res.writeHead(404).end('{}');
  });
  server.once("error", reject);
  server.listen(0, "127.0.0.1", () => resolve({
    url: `http://127.0.0.1:${server.address().port}`,
    requests: () => requests.slice(),
    close: () => { server.close(); },
  }));
});
