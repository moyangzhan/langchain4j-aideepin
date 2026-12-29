-- Add Mint Free 3D Models as an optional hosted MCP service.
-- Idempotent: existing installations with the canonical endpoint are unchanged.

insert into adi_mcp (uuid, title, transport_type, sse_url, sse_timeout, install_type, website, remark, is_enable)
select replace(gen_random_uuid()::text, '-', ''),
       'Mint Free 3D Models',
       'streamable_http',
       'https://mcp.mint.gg/mcp/library',
       30,
       'remote',
       'https://mint.gg/free-3d-models',
       '# Mint Free 3D Models MCP

A read-only remote MCP service operated by Mint (https://mint.gg) for searching more than 700 free CC0 3D models and fetching direct GLB download links. No account or API key is required.

## Tools

- **search_free_3d_models**: Search free CC0 3D models by keyword, style, and triangle budget.
- **get_free_3d_model**: Inspect license, dimensions, triangle count, preview image, and direct GLB link for a model.',
       true
where not exists (
    select 1
    from adi_mcp
    where sse_url = 'https://mcp.mint.gg/mcp/library'
);
