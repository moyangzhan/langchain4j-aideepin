-- ============================================================
-- A7s Analytics (A7s.ai) hosted MCP service preset
-- 新增 A7s Analytics (A7s.ai) 远程 MCP 服务预置
-- ============================================================
--
-- ------------------------ [EN] ------------------------
-- Purpose: add A7s Analytics (A7s.ai) as an optional hosted Streamable HTTP MCP service.
-- Idempotent: existing installations with the canonical endpoint are unchanged.
-- Authentication uses an encrypted user API key bound to the Authorization Bearer header.
--
-- ------------------------ [CN] ------------------------
-- 变更目的：在内置 MCP 服务市场中新增可选的 A7s Analytics (A7s.ai) 远程 Streamable HTTP 服务。
-- 幂等性：若已存在相同端点记录，则保持现状不重复插入。
-- 鉴权方式采用用户加密存储的 API 密钥，并通过 Authorization Bearer 请求头传递。
--
-- ============================================================

insert into adi_mcp (uuid, title, transport_type, sse_url, sse_timeout, install_type, customized_param_definitions,
                     website, remark, is_enable)
select replace(gen_random_uuid()::text, '-', ''),
       'A7s Analytics (A7s.ai)',
       'streamable_http',
       'https://a7s.ai/mcp',
       30,
       'remote',
       '[
         {
           "name": "A7S_API_KEY",
           "title": "A7s Analytics (A7s.ai) API Key",
           "require_encrypt": true,
           "bind_type": "header",
           "bind_name": "Authorization",
           "bind_value_template": "Bearer {value}"
         }
       ]',
       'https://a7s.ai',
       '# A7s Analytics (A7s.ai) MCP

Remote MCP service for privacy-first web analytics, AI crawler and GEO visibility, Google Search Console, Cloudflare edge logs, and revenue attribution.

## Setup

1. Create a workspace API key (`a7s_...`) under **Settings -> API Keys** at [a7s.ai](https://a7s.ai) (Free plan includes 5 sites, 100,000 human page views/month, and 100 MCP/API queries/month).
2. Enter the key as `A7S_API_KEY` when configuring this service. It is stored encrypted and sent via the `Authorization: Bearer` header (never in the URL).
3. New API keys start with read-only `stats:read` access; optional write or metered scopes can be enabled separately in your A7s.ai workspace settings. See the [MCP documentation](https://a7s.ai/docs/mcp) for details.

## Representative Read-Only Tools (`stats:read`)

- **list_sites** / **get_workspace_overview**: List accessible sites and multi-site traffic and revenue rollups.
- **get_top_stats** / **get_timeseries** / **get_breakdown**: Query visitors, pageviews, sources, pages, UTMs, and period comparisons.
- **get_ai_readers** / **get_realtime**: Inspect AI crawlers, fetchers, browser agents, and live activity.
- **get_search_console_summary** / **get_seo_opportunities**: Query Google Search Console metrics and SEO radars.
- **get_cloudflare_ai_crawlers** / **get_revenue**: Inspect edge AI crawler paths and attributed revenue (plan and integration dependent).',
       true
where not exists (
    select 1
    from adi_mcp
    where sse_url = 'https://a7s.ai/mcp'
);
