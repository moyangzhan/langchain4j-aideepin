-- Add Magic Hour as an optional hosted MCP service. Each user provides an API key.
-- Idempotent: existing installations with the canonical endpoint are unchanged.

insert into adi_mcp (uuid, title, transport_type, sse_url, sse_timeout, install_type, customized_param_definitions, website,
                     remark, is_enable)
select replace(gen_random_uuid()::text, '-', ''),
       'Magic Hour',
       'streamable_http',
       'https://mcp.magichour.ai/?profile=core',
       60,
       'remote',
       '[
         {
           "name": "MAGIC_HOUR_API_KEY",
           "title": "Magic Hour API key",
           "require_encrypt": true,
           "bind_type": "header",
           "bind_name": "Authorization",
           "bind_value_template": "Bearer {value}"
         }
       ]'::jsonb,
       'https://docs.magichour.ai/integration/model-context-protocol',
       '# Magic Hour MCP

Generate and edit images, video and audio. Create an API key at [magichour.ai/developer](https://magichour.ai/developer). Generating uses credits from your Magic Hour account.

## Tools

- **generate_image** and **edit_image**: Create or change an image.
- **create_video_from_text** and **create_video_from_image**: Create a video.
- **create_lip_sync_video**, **swap_face_in_video** and **translate_video**: Change an existing video.
- **ai_voice_generator_create_audio**: Turn text into speech.
- **wait_for_image_project**, **wait_for_video_project** and **wait_for_audio_project**: Get the finished file by project ID. Tool calls here end after 60 seconds, so ask for waits of up to 50 seconds (`timeout_seconds`). If the file is not ready, wait again with the same ID instead of generating again.

A wrong key still lists the tools. Each call then returns "Authentication required".',
       true
where not exists (
    select 1
    from adi_mcp
    where sse_url = 'https://mcp.magichour.ai/?profile=core'
);
