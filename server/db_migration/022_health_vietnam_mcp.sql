-- Add Health Vietnam as an optional hosted MCP service.
-- Idempotent: existing installations with the canonical endpoint are unchanged.

insert into adi_mcp (uuid, title, transport_type, sse_url, sse_timeout, install_type, website, remark, is_enable)
select replace(gen_random_uuid()::text, '-', ''),
       'Health Vietnam',
       'streamable_http',
       'https://healthvietnam.com/mcp',
       30,
       'remote',
       'https://github.com/healthvietnam/healthvietnam.com',
       '# Health Vietnam MCP

A read-only clinical and nutrition knowledge MCP service across 21 specialties and 15 languages. No account, API key, or personal health data (PHI) is required (informational and educational use only; non-diagnostic; CC BY 4.0).

## Tools

- **search_medical_guides**: Search evidence-based medical and nutrition guides across 21 specialties.
- **get_medical_knowledge_graph**: Query clinical entities and cross-specialty graph relationships.
- **list_health_topics**: Browse curated health topics and clinical tool categories.
- **recommend_clinical_tools**: Match questions to relevant deterministic clinical calculators and screeners.
- **calculate_health_metric**: Run 37 validated calculations (including WHO Asia-Pacific BMI/TDEE, CKD-EPI 2021 eGFR, and ADAG HbA1c).
- **get_clinical_methodology**: Inspect underlying equations, guideline sources, citations, and non-diagnostic scope.',
       true
where not exists (
    select 1
    from adi_mcp
    where sse_url = 'https://healthvietnam.com/mcp'
);
