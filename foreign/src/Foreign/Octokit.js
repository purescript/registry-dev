import { Octokit } from "@octokit/rest";

export const newOctokitImpl = (auth, baseUrl) => new Octokit({ auth, baseUrl });

// One physical request. Iris owns the deadline and retries for each page.
export async function requestImpl(octokit, route, options, signal, onError, onSuccess) {
  const { args, headers, paginate, page } = options;
  const request = route.startsWith("GET ") ? { signal } : { signal, redirect: "error" };
  try {
    const response = await octokit.request(route, {
      ...args, headers, request,
      ...(paginate && { per_page: 100 }),
      ...(page > 1 && { page }),
    });
    return onSuccess({
      value: response.data,
      more: paginate && /;\s*rel="next"/.test(response.headers.link || ""),
    });
  } catch (error) {
    const statusCode = error.response?.status ?? 0;
    const message = error.response?.data?.message ?? error.message;
    const headers = error.response?.headers;
    const limited = statusCode === 429 || (statusCode === 403 &&
      (headers?.["x-ratelimit-remaining"] === "0" || headers?.["retry-after"] || /rate limit/i.test(message)));
    return onError({ statusCode, message, limited: Boolean(limited) });
  }
}
