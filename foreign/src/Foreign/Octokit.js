import { Octokit as GitHubOctokit } from "@octokit/rest";
import { retry } from "@octokit/plugin-retry";
import { throttling } from "@octokit/plugin-throttling";

const Octokit = GitHubOctokit.plugin(retry, throttling);

export const newOctokitImpl = (authToken, baseUrl) => {
  const octokit = new Octokit({
    auth: authToken,
    baseUrl,
    request: {
      per_page: 100, // this is the maximum
    },
    throttle: {
      onRateLimit: (retryAfter, options) => {
        // Retry twice after hitting a rate limit error, then give up
        if (options.method === "GET" && options.request.retryCount <= 2) {
          return true;
        }
      },
      onSecondaryRateLimit: (retryAfter, options) => {},
    },
  });
  return octokit;
};

export function requestImpl(octokit, route, headers, args, signal, onError, onSuccess) {
  const request = route.startsWith("GET ")
    ? { signal }
    : { signal, retries: 0, redirect: "error" };
  return octokit
    .request(route, { ...args, headers, request })
    .then((data) => onSuccess(data))
    .catch((err) => onError(err));
}

export function paginateImpl(
  octokit,
  route,
  headers,
  args,
  signal,
  onError,
  onSuccess
) {
  // paginate rebuilds each request from method, URL and headers only.
  const page = octokit.request.defaults({ request: { signal } });
  return octokit
    .paginate(page, octokit.request.endpoint.merge(route, { ...args, headers }))
    .then((data) => onSuccess(data))
    .catch((err) => onError(err));
}
