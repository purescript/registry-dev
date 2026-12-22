import { createServer } from "node:http";

export const startBucket = (statuses) => () => new Promise((resolve, reject) => {
  const requests = [];
  const server = createServer((req, res) => {
    const status = statuses[requests.length] ?? 500;
    requests.push(`${req.method} ${req.url.split("?")[0]}`);
    if (status === 0) req.socket.destroy(); // Drop the reply after receiving the request.
    else res.writeHead(status).end();
  });
  server.once("error", reject);
  server.listen(0, "127.0.0.1", () => resolve({
    url: `http://127.0.0.1:${server.address().port}`,
    requests: () => requests.slice(),
    close: () => { server.close(); },
  }));
});
