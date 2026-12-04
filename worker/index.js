// Serves the static site and 301-redirects alias hostnames to the canonical one.
const CANONICAL_HOST = "robustpcra.com";
const ALIAS_HOSTS = new Set([
  "www.robustpcra.com",
  "robustpcra.org",
  "www.robustpcra.org",
]);

export default {
  async fetch(request, env) {
    const url = new URL(request.url);
    if (ALIAS_HOSTS.has(url.hostname)) {
      url.protocol = "https:";
      url.hostname = CANONICAL_HOST;
      return Response.redirect(url.toString(), 301);
    }
    return env.ASSETS.fetch(request);
  },
};
