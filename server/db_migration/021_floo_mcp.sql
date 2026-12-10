-- Add Floo as an optional hosted MCP service.
-- Idempotent: existing installations with the canonical endpoint are unchanged.
-- Each user supplies their own Floo API key, bound to the Authorization header
-- as "Bearer <key>" via the HTTP parameter binding fields (see docs/en/guide/mcp/mcp.md).

insert into adi_mcp (uuid, title, transport_type, sse_url, sse_timeout, install_type, customized_param_definitions, website, remark, is_enable)
select replace(gen_random_uuid()::text, '-', ''),
       'Floo',
       'streamable_http',
       'https://api.getfloo.com/mcp',
       30,
       'remote',
       '[
          {
            "name": "FLOO_KEY",
            "title": "Floo API key",
            "require_encrypt": true,
            "bind_type": "header",
            "bind_name": "Authorization",
            "bind_value_template": "Bearer {value}"
          }
        ]',
       'https://getfloo.com',
       '# Floo MCP

Floo - build and run production web apps with your agent: hosting, Postgres, auth, scheduled jobs and storage, managed through MCP.

Sign up at [getfloo.com](https://getfloo.com) and create an API key, then enter it as the FLOO_KEY parameter when configuring this service. The key is sent as an Authorization: Bearer header. See the [MCP guide](https://getfloo.com/docs/guides/mcp) for details.',
       true
where not exists (
    select 1
    from adi_mcp
    where sse_url = 'https://api.getfloo.com/mcp'
);
