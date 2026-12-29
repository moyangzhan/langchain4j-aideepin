# Outbound Request Security

> [← Developer Docs](index.md) · [简体中文](../../cn/dev/security.md)

## 1. Scope of This Page

Outbound requests are HTTP(S) connections the server opens towards third-party services or
internal addresses. This page lists every outbound request surface of the system, who controls
its target URL, the protection applied, and the risks that are kept on purpose. It is written
for deployers and for security auditors, and can be cited directly as the remediation note for
SSRF-class findings.

## 2. Surface Inventory

| # | Surface | Who controls the target URL | Protection |
| --- | --- | --- | --- |
| 1 | Workflow HTTP request node | The user, in the node config | `HttpRequestGuard`: protocol, deny, allow and request-scope rules, re-decided for every redirect hop and inside DNS resolution |
| 2 | Workflow mail node | The user, in the node SMTP config | `MailSendGuard`: the target is decided without DNS before the connection, then again on the resolved IPs |
| 3 | Draw result image fetch | The model platform response | `EgressUrlFetcher` with the egress ACL, see section 3 |
| 4 | ASR audio fetch | The model platform response | The same fetcher, see section 3 |
| 5 | MCP transport URL (`mcp.sse_url`) | Admin only (`AdminMcpController`; the chat side can only list servers) | No ACL, accepted, see section 4 |
| 6 | Model platform base URLs, search engine endpoint, OSS storage endpoint | Deployer config | No ACL, accepted, see section 4 |

A URL a user fills in is fetched by the server only through surfaces 1 and 2, both guarded.
Surfaces 3 and 4 fetch URLs a model platform returned; they share the guarded fetch entry of
section 3, so no unguarded server-side fetch of a user-entered URL exists.

## 3. The Guarded Fetch of Model-Platform URLs

A draw flow stores the generated image by fetching the URL the platform returned; speech
recognition fetches the audio URL a TTS platform registered earlier. Both go through one entry,
`com.moyz.adi.common.security.acl.EgressUrlFetcher`, so a compromised or hostile upstream
cannot point the server at internal addresses:

- Every hop of the redirect chain is decided against the egress policy before its connection
  opens; redirects are followed manually with a limit of 5 hops.
- The policy is the `acl_` rule set of `EgressAcl` (protocol set, deny hosts and ports, allow
  hosts and ports, request scope), stored in the sys-config key `model_output_url_acl` and
  maintained under System Settings -> Egress Policy. The default policy allows public IPs only;
  a missing or invalid policy falls back to the default as a whole.
- The response body must match the content type the consumer expects (`image/` for the draw
  flow, `audio/` for speech recognition; `application/octet-stream` passes because some CDNs
  label images with it), and is capped at 100 MB while streaming into storage.
- A denied fetch raises error `A0089` (`A_REMOTE_FETCH_BLOCKED`) and the draw or the
  recognition fails with that message; connection failures surface as a generic save error.

Accepted limitation: the verdict resolves the host with the JDK parser and `HttpURLConnection`
resolves it again inside, so a DNS record that changes between the two resolutions can still
divert the connection (DNS rebinding). The mail node accepts the same window; closing it needs
a DNS hook the JDK client does not offer.

Convention: server-side fetching of a model-returned URL must go through
`EgressUrlFetcher`. New fetch code that bypasses this entry is outside the policy.

## 4. Surfaces Without the ACL

**MCP transport URL.** Only the admin can write `mcp.sse_url`. A hostile MCP provider can
already return arbitrary content through its own API; what SSRF would add is reaching internal
services from the server's network position, which is marginal for an admin-only setting.
Accepted as a documented risk.

**Model platform base URLs, search engine endpoint, OSS storage endpoint.** The deployer
enters these values, and entering one is the trust decision: users attach only platforms they
trust, and a self-hosted endpoint may legitimately be an internal address (for example MinIO on
the internal network), which a public-only policy would break. Not guarded on purpose.

## 5. What the Protection Does Not Cover

- Content fetched from a public URL can still be malicious. Size and content-type checks only
  cap what gets stored; the bytes themselves are not inspected. Because
  `application/octet-stream` passes, mislabeled non-image content can be stored.
- A platform that wants to leak data does not need SSRF: its API responses already flow back to
  the user. The policy only closes the path towards internal addresses.
- Future fetch code that bypasses the guarded entry (see the convention in section 3).

---

Previous: [Database Design Conventions](database.md) · Next: [Back to contents](../index.md)
