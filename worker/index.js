// Serves the static site and 301-redirects alias hostnames, and plain HTTP on
// the canonical host, to https://robustpcra.org.
const CANONICAL_HOST = "robustpcra.org";
const ALIAS_HOSTS = new Set([
  "www.robustpcra.org",
  "robustpcra.com",
  "www.robustpcra.com",
]);

export default {
  async fetch(request, env) {
    const url = new URL(request.url);
    const insecureCanonical = url.hostname === CANONICAL_HOST && url.protocol === "http:";
    if (ALIAS_HOSTS.has(url.hostname) || insecureCanonical) {
      url.protocol = "https:";
      url.hostname = CANONICAL_HOST;
      return Response.redirect(url.toString(), 301);
    }
    return env.ASSETS.fetch(request);
  },
};
