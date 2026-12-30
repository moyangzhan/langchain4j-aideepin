-- noinspection SqlNoDataSourceInspectionForFile

-- noinspection SqlNoDataSourceInspectionForFile

-- Install pgvector extension (https://github.com/pgvector/pgvector)
-- Install Apache AGE extension (https://github.com/apache/age)
-- CREATE EXTENSION IF NOT EXISTS vector;
-- CREATE EXTENSION IF NOT EXISTS age;

SET client_encoding = 'UTF8';
CREATE SCHEMA public;

-- ============================================================
-- Table of contents (modules in file order)
-- ============================================================
-- Common                          update_modified_column() trigger function
-- Drawing                         adi_draw, adi_draw_star, adi_draw_comment
-- Model Platform & AI Model       adi_model_platform, adi_ai_model
-- Character                       adi_character_preset, adi_character, adi_character_preset_rel,
--                                 adi_character_memory_episodic, adi_character_memory_semantic,
--                                 adi_character_memory_instruction, adi_character_message,
--                                 adi_character_message_ref_embedding, adi_character_message_ref_graph,
--                                 adi_character_message_ref_memory_embedding
-- LLM Call Record                 adi_llm_call_record
-- File & Prompt                   adi_file, adi_prompt
-- System Config & User            adi_sys_config, adi_user, adi_user_day_cost, adi_user_ext_api_key
-- Knowledge Base                  adi_knowledge_base, adi_document, adi_document_segment,
--                                 adi_document_segment_question, adi_document_segment_child_chunk,
--                                 adi_knowledge_base_star, adi_knowledge_base_message,
--                                 adi_knowledge_base_message_ref_embedding
--   Graph RAG                     adi_knowledge_base_graph_segment, adi_knowledge_base_message_ref_graph
-- Workflow                        adi_workflow_component, adi_workflow, adi_workflow_node,
--                                 adi_workflow_edge, adi_workflow_runtime, adi_workflow_runtime_node
-- MCP                             adi_mcp, adi_user_mcp
-- Graph Provenance & Index Task   adi_document_graph_vertex, adi_document_graph_edge, adi_index_task

-- ============================================================
-- Common: update_time trigger function
-- ============================================================
CREATE OR REPLACE FUNCTION update_modified_column()
    RETURNS TRIGGER AS
$$
BEGIN
    NEW.update_time = CURRENT_TIMESTAMP;
    RETURN NEW;
END;
$$ language 'plpgsql';

-- ============================================================
-- Drawing: AI image generation and gallery
-- ============================================================

-- Original table name: adi_ai_image
CREATE TABLE adi_draw
(
    id                    bigserial primary key,
    user_id               bigint        default 0                 not null,
    uuid                  varchar(32)   default ''                not null,
    ai_model_id           bigint        default 0                 not null,
    ai_model_name         varchar(45)   default ''                not null,
    prompt                varchar(1024) default ''                not null,
    negative_prompt       varchar(1024) default ''                not null,
    generate_size         varchar(20)   default ''                not null,
    generate_quality      varchar(20)   default ''                not null,
    generate_number       integer       default 1                 not null,
    generate_seed         integer       default -1                not null,
    dynamic_params        jsonb         default '{}'              not null,
    original_image        varchar(1000) default ''                not null,
    mask_image            varchar(1000) default ''                not null,
    resp_images_path      varchar(2048) default ''                not null,
    generated_images      varchar(2048) default ''                not null,
    interacting_method    smallint      default 1                 not null,
    process_status        smallint      default 1                 not null,
    process_status_remark varchar(250)  default ''                not null,
    is_public             boolean       default false             not null,
    with_watermark        boolean       default false             not null,
    star_count            int           default 0                 not null,
    duration              int           default 0                 not null,
    create_time           timestamp     default CURRENT_TIMESTAMP not null,
    update_time           timestamp     default CURRENT_TIMESTAMP not null,
    is_deleted            boolean       default false             not null,
    CONSTRAINT adi_draw_generate_number_check CHECK ((generate_number >= 1)),
    CONSTRAINT adi_draw_process_status_check CHECK ((process_status = ANY (ARRAY [1, 2, 3]))),
    CONSTRAINT adi_draw_user_id_check CHECK ((user_id >= 0))
);
ALTER TABLE ONLY adi_draw
    ADD CONSTRAINT udx_uuid UNIQUE (uuid);
COMMENT ON TABLE adi_draw IS 'Image generation task';
COMMENT ON COLUMN adi_draw.user_id IS 'User ID';
COMMENT ON COLUMN adi_draw.uuid IS 'UUID of the request of generated images';
COMMENT ON COLUMN adi_draw.ai_model_name IS 'Image model name';
COMMENT ON COLUMN adi_draw.prompt IS 'The prompt for generating images';
COMMENT ON COLUMN adi_draw.generate_size IS 'Image generation size';
COMMENT ON COLUMN adi_draw.generate_quality IS 'Image generation quality';
COMMENT ON COLUMN adi_draw.generate_number IS 'Number of images to generate (limited by model max_images)';
COMMENT ON COLUMN adi_draw.generate_seed IS 'Random seed for reproducible generation';
COMMENT ON COLUMN adi_draw.original_image IS 'Original image UUID (required for interacting method 2 or 3)';
COMMENT ON COLUMN adi_draw.mask_image IS 'Deprecated. The UUID of the mask image for editing (interacting method 2)';
COMMENT ON COLUMN adi_draw.resp_images_path IS 'URLs of generated images from API response, comma-separated';
COMMENT ON COLUMN adi_draw.generated_images IS 'The UUID of the generated images, separated by commas';
COMMENT ON COLUMN adi_draw.interacting_method IS 'Image generation type: 1=Text to Image, 2=Image Editing, 3=Image to Image, 4=Background Generation, 5=Style Transfer';
COMMENT ON COLUMN adi_draw.process_status IS 'Task status: 1=In progress, 2=Failed, 3=Success';
COMMENT ON COLUMN adi_draw.process_status_remark IS 'Image generation status remark';
COMMENT ON COLUMN adi_draw.is_public IS 'Whether the image is publicly visible';
COMMENT ON COLUMN adi_draw.with_watermark IS 'Whether the image has a watermark';
COMMENT ON COLUMN adi_draw.star_count IS 'Like count';
COMMENT ON COLUMN adi_draw.create_time IS 'Creation time';
COMMENT ON COLUMN adi_draw.update_time IS 'Last update time';
COMMENT ON COLUMN adi_draw.is_deleted IS 'Whether the record is soft-deleted';

CREATE TRIGGER trigger_draw_update_time
    BEFORE UPDATE
    ON adi_draw
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();

CREATE TABLE adi_draw_star
(
    id          bigserial primary key,
    user_id     bigint    default 0                 not null,
    draw_id     bigint    default 0                 not null,
    create_time timestamp default CURRENT_TIMESTAMP not null,
    update_time timestamp default CURRENT_TIMESTAMP not null,
    is_deleted  boolean   default false             not null
);
CREATE TRIGGER trigger_draw_star_update_time
    BEFORE UPDATE
    ON adi_draw_star
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();

CREATE TABLE adi_draw_comment
(
    id          bigserial primary key,
    uuid        varchar(32) default ''                not null,
    user_id     bigint      default 0                 not null,
    draw_id     bigint      default 0                 not null,
    remark      text        default ''                not null,
    create_time timestamp   default CURRENT_TIMESTAMP not null,
    update_time timestamp   default CURRENT_TIMESTAMP not null,
    is_deleted  boolean     default false             not null
);
CREATE TRIGGER trigger_draw_comment_update_time
    BEFORE UPDATE
    ON adi_draw_comment
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();

-- ============================================================
-- Model Platform & AI Model: model provider and model configuration
-- ============================================================

-- In versions 3.15.0 and below, model platform data was stored in adi_sys_config
-- Manually migrate these config items: deepseek_setting, openai_setting, dashscope_setting, ollama_setting, siliconflow_setting
CREATE TABLE adi_model_platform
(
    id                       bigserial primary key,
    name                     varchar(45)   default ''                not null,
    title                    varchar(45)   default ''                not null,
    base_url                 varchar(250)  default ''                not null,
    api_key                  varchar(500)  default ''                not null,
    remark                   varchar(1000) default ''                not null,
    is_proxy_enable          boolean       default false             not null,
    is_openai_api_compatible boolean       default false             not null,
    create_time              timestamp     default CURRENT_TIMESTAMP not null,
    update_time              timestamp     default CURRENT_TIMESTAMP not null,
    is_deleted               boolean       default false             not null
);

COMMENT ON TABLE adi_model_platform IS 'Model platform (model provider)';
COMMENT ON COLUMN adi_model_platform.name IS 'Model provider name, e.g., openai, dashscope, ollama';
COMMENT ON COLUMN adi_model_platform.title IS 'Model provider title, a more readable name, e.g., OpenAI, DeepSeek';
COMMENT ON COLUMN adi_model_platform.base_url IS 'API base URL of the model provider';
COMMENT ON COLUMN adi_model_platform.api_key IS 'API Key of the model provider, encrypted with the enc:v1: prefix when saved through the service layer; values written directly by SQL stay plaintext';
COMMENT ON COLUMN adi_model_platform.is_proxy_enable IS 'Whether to access the model provider API through a proxy';
COMMENT ON COLUMN adi_model_platform.is_openai_api_compatible IS 'Whether compatible with OpenAI API format';
COMMENT ON COLUMN adi_model_platform.remark IS 'Additional remarks about the model provider';

CREATE TRIGGER trigger_model_platform_update_time
    BEFORE UPDATE
    ON adi_model_platform
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();

CREATE TABLE adi_ai_model
(
    id                    bigserial primary key,
    name                  varchar(45)   default ''                not null,
    title                 varchar(45)   default ''                not null,
    type                  varchar(45)   default 'text'            not null,
    setting               varchar(500)  default ''                not null,
    remark                varchar(1000) default '',
    platform              varchar(45)   default ''                not null,
    context_window        int           default 0                 not null,
    max_input_tokens      int           default 0                 not null,
    max_output_tokens     int           default 0                 not null,
    input_types           varchar(100)  default 'text'            not null,
    properties            jsonb         default '{}'              not null,
    response_format_types varchar(200)  default 'text'            not null,
    is_support_web_search boolean       default false             not null,
    is_reasoner           boolean       default false             not null,
    is_thinking_closable  boolean       default false             not null,
    is_free               boolean       default false             not null,
    is_enable             boolean       default false             not null,
    create_time           timestamp     default CURRENT_TIMESTAMP not null,
    update_time           timestamp     default CURRENT_TIMESTAMP not null,
    is_deleted            boolean       default false             not null
);

COMMENT ON TABLE adi_ai_model IS 'AI model';
COMMENT ON COLUMN adi_ai_model.type IS 'Model type: text, image, vision, embedding, rerank, multimodality';
COMMENT ON COLUMN adi_ai_model.name IS 'Model name as defined by the provider, must match exactly';
COMMENT ON COLUMN adi_ai_model.title IS 'Model title, a more readable name, e.g., openai-gpt3';
COMMENT ON COLUMN adi_ai_model.setting IS 'JSON format, e.g., {"voice_for_group1":"v1","voice_for_group2":"v2"}';
COMMENT ON COLUMN adi_ai_model.properties IS 'JSON, e.g., {"dimension":1536} for embedding model, {"voices":["v1","v2","v3"]} for TTS model';
COMMENT ON COLUMN adi_ai_model.remark IS 'Additional remarks about the AI model';
COMMENT ON COLUMN adi_ai_model.platform IS 'Model platform (as model provider): openai, dashscope, ollama';
COMMENT ON COLUMN adi_ai_model.context_window IS 'LLM context window';
COMMENT ON COLUMN adi_ai_model.input_types IS 'Input types: text, image, audio, video';
COMMENT ON COLUMN adi_ai_model.response_format_types IS 'Response format: text, json_object, json_schema';
COMMENT ON COLUMN adi_ai_model.is_support_web_search IS 'Whether web search is supported';
COMMENT ON COLUMN adi_ai_model.is_reasoner IS 'Whether the model is a reasoning model';
COMMENT ON COLUMN adi_ai_model.is_thinking_closable IS 'Whether the thinking process can be toggled off (e.g., Qwen3 yes, DeepSeek-R1 no)';
COMMENT ON COLUMN adi_ai_model.is_enable IS 'Whether the model is available for use';
COMMENT ON COLUMN adi_ai_model.is_free IS 'Whether the model is free to use';
COMMENT ON COLUMN adi_ai_model.create_time IS 'Creation time';
COMMENT ON COLUMN adi_ai_model.update_time IS 'Last update time';

CREATE TRIGGER trigger_ai_model_update_time
    BEFORE UPDATE
    ON adi_ai_model
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();

-- ============================================================
-- Character: persistent personas, presets, and messages
-- ============================================================

CREATE TABLE adi_character_preset
(
    id                bigserial primary key,
    uuid              varchar(32)   default ''                not null,
    title             varchar(45)   default ''                not null,
    remark            varchar(1000) default ''                not null,
    ai_system_message varchar(1000) default ''                not null,
    kb_title          varchar(100)  default ''                not null,
    type              varchar(45)   default ''                not null,
    create_time       timestamp     default CURRENT_TIMESTAMP not null,
    update_time       timestamp     default CURRENT_TIMESTAMP not null,
    is_deleted        boolean       default false             not null
);
COMMENT ON TABLE adi_character_preset IS 'Preset Character table';
COMMENT ON COLUMN adi_character_preset.title IS 'Title';
COMMENT ON COLUMN adi_character_preset.remark IS 'Description';
COMMENT ON COLUMN adi_character_preset.ai_system_message IS 'System message for LLM';
COMMENT ON COLUMN adi_character_preset.kb_title IS 'Knowledge base title to auto-create, empty means no creation';
COMMENT ON COLUMN adi_character_preset.type IS 'Character type (technology/creative/education/business/professional/design/marketing/service/administration/utility)';

create trigger trigger_character_preset
    before update
    on adi_character_preset
    for each row
execute procedure update_modified_column();

CREATE TABLE adi_character
(
    id                        bigserial primary key,
    user_id                   bigint        default 0                 not null,
    uuid                      varchar(32)   default ''                not null,
    title                     varchar(45)   default ''                not null,
    remark                    varchar(500)  default ''                not null,
    ai_system_message         varchar(1000) default ''                not null,
    understand_context_enable boolean       default true              not null,
    llm_temperature           numeric(2, 1) default 0.7               not null,
    mcp_ids                   varchar(1000) default ''                not null,
    kb_ids                    varchar(1000) default ''                not null,
    answer_content_type       smallint      default 1                 not null,
    is_autoplay_answer        boolean       default true              not null,
    is_enable_thinking        boolean       default false             not null,
    is_enable_web_search      boolean       default false             not null,
    audio_config              jsonb         default '{}'              not null,
    api_key_hash              varchar(64)   default ''                not null,
    api_key                   varchar(200)  default ''                not null,
    create_time               timestamp     default CURRENT_TIMESTAMP not null,
    update_time               timestamp     default CURRENT_TIMESTAMP not null,
    is_deleted                boolean       default false             not null
);

COMMENT ON TABLE adi_character IS 'Character table (represents a persistent persona with long-term memory, not a one-off session)';
COMMENT ON COLUMN adi_character.user_id IS 'User ID';
COMMENT ON COLUMN adi_character.title IS 'Title, e.g., Sherlock Holmes';
COMMENT ON COLUMN adi_character.remark IS 'Remark, e.g., Brilliant detective with keen observation skills';
COMMENT ON COLUMN adi_character.ai_system_message IS 'Character setting content, e.g., You are Sherlock Holmes, a brilliant detective known for your keen observation skills';
COMMENT ON COLUMN adi_character.llm_temperature IS 'LLM response creativity/randomness';
COMMENT ON COLUMN adi_character.mcp_ids IS 'Enabled MCP service IDs, comma-separated';
COMMENT ON COLUMN adi_character.kb_ids IS 'Associated knowledge base IDs, comma-separated';
COMMENT ON COLUMN adi_character.answer_content_type IS 'Response content type: 1=Auto, 2=Text, 3=Audio';
COMMENT ON COLUMN adi_character.is_autoplay_answer IS 'Whether audio responses play automatically';
COMMENT ON COLUMN adi_character.is_enable_thinking IS 'Whether thinking/reasoning process is enabled (effective only if the model supports it)';
COMMENT ON COLUMN adi_character.is_enable_web_search IS 'Whether to enable web search';
COMMENT ON COLUMN adi_character.audio_config IS 'Audio configuration, stored in JSON format, e.g., {"voice":{"param_name":"longyingda","model":"cosyvoice-v2","platform":"dashscope"}}';
COMMENT ON COLUMN adi_character.api_key IS 'API key for external system integration (AES encrypted)';
COMMENT ON COLUMN adi_character.api_key_hash IS 'SHA-256 hex of the plaintext API key, for exact-match validation lookups';
CREATE INDEX idx_character_api_key_hash ON adi_character (api_key_hash);


CREATE TRIGGER trigger_character_update_time
    BEFORE UPDATE
    ON adi_character
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();


CREATE TABLE adi_character_preset_rel
(
    id                bigserial primary key,
    uuid              varchar(32) default ''                not null,
    user_id           bigint      default 0                 not null,
    preset_character_id bigint    default 0                 not null,
    user_character_id   bigint    default 0                 not null,
    create_time       timestamp   default CURRENT_TIMESTAMP not null,
    update_time       timestamp   default CURRENT_TIMESTAMP not null,
    is_deleted        boolean     default false             not null
);

COMMENT ON TABLE adi_character_preset_rel IS 'Preset Character Relation table';
COMMENT ON COLUMN adi_character_preset_rel.user_id IS 'User ID';
COMMENT ON COLUMN adi_character_preset_rel.preset_character_id IS 'Preset character ID';
COMMENT ON COLUMN adi_character_preset_rel.user_character_id IS 'User character ID';

create trigger trigger_character_preset_rel
    before update
    on adi_character_preset_rel
    for each row
execute procedure update_modified_column();

CREATE TABLE adi_character_memory_episodic
(
    id            bigserial primary key,
    uuid          varchar(32) default ''               not null,
    character_id  bigint      default 0                not null,
    content       text        default ''               not null,
    event_type    varchar(20) default ''               not null,
    importance    int         default 3                not null,
    source_msg_id bigint      default -1               not null,
    user_id       bigint      default -1               not null,
    hit_count     int         default 0                not null,
    word_count    int         GENERATED ALWAYS AS (char_length(content)) STORED not null,
    create_time   timestamp   default CURRENT_TIMESTAMP not null,
    update_time   timestamp   default CURRENT_TIMESTAMP not null,
    is_deleted    boolean     default false            not null
);

COMMENT ON TABLE  adi_character_memory_episodic IS 'Episodic character memory (append-only timeline events) - single source of truth for memory content and structured fields';
COMMENT ON COLUMN adi_character_memory_episodic.uuid IS 'Memory UUID (UUID v7, 32 chars without dashes). The vector table primary key is this value in canonical 36-char dashed form; join key across vector/graph derived layers';
COMMENT ON COLUMN adi_character_memory_episodic.character_id IS 'Owning character id (adi_character.id); timeline and cleanup enumeration key';
COMMENT ON COLUMN adi_character_memory_episodic.content IS 'Memory content of the event';
COMMENT ON COLUMN adi_character_memory_episodic.event_type IS 'Event type code (see EventType enum)';
COMMENT ON COLUMN adi_character_memory_episodic.importance IS 'Importance clamped to 1-5 at write time';
COMMENT ON COLUMN adi_character_memory_episodic.source_msg_id IS 'Source character message id for traceability';
COMMENT ON COLUMN adi_character_memory_episodic.user_id IS 'Owner user id (character owner), resolved at write time';
COMMENT ON COLUMN adi_character_memory_episodic.hit_count IS 'Retrieval hit count (incremented on recall)';
COMMENT ON COLUMN adi_character_memory_episodic.word_count IS 'Character count of the content';
COMMENT ON COLUMN adi_character_memory_episodic.create_time IS 'Event creation time';
COMMENT ON COLUMN adi_character_memory_episodic.update_time IS 'Last update time';
COMMENT ON COLUMN adi_character_memory_episodic.is_deleted IS 'Whether the record is soft-deleted (deletion removes the vector row first, then soft-deletes this row)';

CREATE UNIQUE INDEX IF NOT EXISTS uk_character_memory_episodic_uuid ON adi_character_memory_episodic (uuid);
CREATE INDEX IF NOT EXISTS idx_character_memory_episodic_character_time ON adi_character_memory_episodic (character_id, create_time);

DROP TRIGGER IF EXISTS trigger_character_memory_episodic_update_time ON adi_character_memory_episodic;
CREATE TRIGGER trigger_character_memory_episodic_update_time
    before update
    on adi_character_memory_episodic
    for each row
execute procedure update_modified_column();

CREATE TABLE adi_character_memory_semantic
(
    id           bigserial primary key,
    uuid         varchar(32) default ''               not null,
    character_id bigint      default 0                not null,
    content      text        default ''               not null,
    user_id      bigint      default -1               not null,
    hit_count    int         default 0                not null,
    word_count   int         GENERATED ALWAYS AS (char_length(content)) STORED not null,
    create_time  timestamp   default CURRENT_TIMESTAMP not null,
    update_time  timestamp   default CURRENT_TIMESTAMP not null,
    is_deleted   boolean     default false            not null
);

COMMENT ON TABLE  adi_character_memory_semantic IS 'Semantic character memory (mergeable facts about the user) - single source of truth for memory content';
COMMENT ON COLUMN adi_character_memory_semantic.uuid IS 'Memory UUID (UUID v7, 32 chars without dashes). The vector table primary key is this value in canonical 36-char dashed form; join key across vector/graph derived layers';
COMMENT ON COLUMN adi_character_memory_semantic.character_id IS 'Owning character id (adi_character.id)';
COMMENT ON COLUMN adi_character_memory_semantic.content IS 'Memory content; one fact = one row';
COMMENT ON COLUMN adi_character_memory_semantic.user_id IS 'Owner user id (character owner), resolved at write time';
COMMENT ON COLUMN adi_character_memory_semantic.hit_count IS 'Retrieval hit count (incremented on recall)';
COMMENT ON COLUMN adi_character_memory_semantic.word_count IS 'Character count of the content';
COMMENT ON COLUMN adi_character_memory_semantic.create_time IS 'Creation time; backfilled rows take the migration time';
COMMENT ON COLUMN adi_character_memory_semantic.update_time IS 'Last update time';
COMMENT ON COLUMN adi_character_memory_semantic.is_deleted IS 'Whether the record is soft-deleted (deletion removes the vector row first, then soft-deletes this row)';

CREATE UNIQUE INDEX IF NOT EXISTS uk_character_memory_semantic_uuid ON adi_character_memory_semantic (uuid);
CREATE INDEX IF NOT EXISTS idx_character_memory_semantic_character ON adi_character_memory_semantic (character_id);

DROP TRIGGER IF EXISTS trigger_character_memory_semantic_update_time ON adi_character_memory_semantic;
CREATE TRIGGER trigger_character_memory_semantic_update_time
    before update
    on adi_character_memory_semantic
    for each row
execute procedure update_modified_column();

CREATE TABLE adi_character_memory_instruction
(
    id            bigserial primary key,
    uuid          varchar(32) default ''               not null,
    character_id  bigint      default 0                not null,
    content       text        default ''               not null,
    source_msg_id bigint      default -1               not null,
    user_id       bigint      default -1               not null,
    word_count    int         GENERATED ALWAYS AS (char_length(content)) STORED not null,
    create_time   timestamp   default CURRENT_TIMESTAMP not null,
    update_time   timestamp   default CURRENT_TIMESTAMP not null,
    is_deleted    boolean     default false            not null
);

COMMENT ON TABLE  adi_character_memory_instruction IS 'Instruction character memory (mergeable behaviour rules for the assistant) - single source of truth for memory content';
COMMENT ON COLUMN adi_character_memory_instruction.uuid IS 'Memory UUID (UUID v7, 32 chars without dashes)';
COMMENT ON COLUMN adi_character_memory_instruction.character_id IS 'Owning character id (adi_character.id); rules are scoped per user x character';
COMMENT ON COLUMN adi_character_memory_instruction.content IS 'Memory content; one rule = one row';
COMMENT ON COLUMN adi_character_memory_instruction.source_msg_id IS 'Source character message id (the turn the rule was learned from)';
COMMENT ON COLUMN adi_character_memory_instruction.user_id IS 'Owner user id (character owner), resolved at write time';
COMMENT ON COLUMN adi_character_memory_instruction.word_count IS 'Character count of the content';
COMMENT ON COLUMN adi_character_memory_instruction.create_time IS 'Creation time';
COMMENT ON COLUMN adi_character_memory_instruction.update_time IS 'Last update time';
COMMENT ON COLUMN adi_character_memory_instruction.is_deleted IS 'Whether the record is soft-deleted';

CREATE UNIQUE INDEX IF NOT EXISTS uk_character_memory_instruction_uuid ON adi_character_memory_instruction (uuid);
CREATE INDEX IF NOT EXISTS idx_character_memory_instruction_character ON adi_character_memory_instruction (character_id);

DROP TRIGGER IF EXISTS trigger_character_memory_instruction_update_time ON adi_character_memory_instruction;
CREATE TRIGGER trigger_character_memory_instruction_update_time
    before update
    on adi_character_memory_instruction
    for each row
execute procedure update_modified_column();

CREATE TABLE adi_character_message
(
    id                              bigserial primary key,
    parent_message_id               bigint        default 0                 not null,
    character_id                    bigint        default 0                 not null,
    character_uuid                  varchar(32)   default ''                not null,
    content_type                    smallint      default 2                 not null,
    remark                          text          default ''                not null,
    processed_remark                text          default ''                not null,
    thinking_content                text          default ''                not null,
    audio_uuid                      varchar(32)   default ''                not null,
    audio_duration                  integer       default 0                 not null,
    uuid                            varchar(32)   default ''                not null,
    message_role                    integer       default 1                 not null,
    user_id                         bigint        default 0                 not null,
    ai_model_id                     bigint        default 0                 not null,
    attachments                     varchar(1000) default ''                not null,
    create_time                     timestamp     default CURRENT_TIMESTAMP not null,
    update_time                     timestamp     default CURRENT_TIMESTAMP not null,
    is_ref_embedding                boolean       default false             not null,
    is_ref_graph                    boolean       default false             not null,
    is_ref_memory_embedding         boolean       default false             not null,
    is_deleted                      boolean       default false             not null
);

COMMENT ON TABLE adi_character_message IS 'Character Message table';
COMMENT ON COLUMN adi_character_message.parent_message_id IS 'Parent message ID';
COMMENT ON COLUMN adi_character_message.character_id IS 'Character ID';
COMMENT ON COLUMN adi_character_message.character_uuid IS 'Character UUID';
COMMENT ON COLUMN adi_character_message.remark IS 'Original message (e.g., user question, AI answer)';
COMMENT ON COLUMN adi_character_message.processed_remark IS 'Processed message (e.g., user question + knowledge base context for LLM input, or AI response after compliance filtering)';
COMMENT ON COLUMN adi_character_message.content_type IS 'Message content type: 2=Text, 3=Audio';
COMMENT ON COLUMN adi_character_message.uuid IS 'Unique identifier for the message';
COMMENT ON COLUMN adi_character_message.audio_uuid IS 'Audio file UUID (references adi_file.uuid)';
COMMENT ON COLUMN adi_character_message.audio_duration IS 'Audio duration in seconds';
COMMENT ON COLUMN adi_character_message.message_role IS 'Message role: 1=User, 2=System, 3=Assistant';
COMMENT ON COLUMN adi_character_message.user_id IS 'User ID';
COMMENT ON COLUMN adi_character_message.ai_model_id IS 'adi_ai_model id';
COMMENT ON COLUMN adi_character_message.attachments IS 'Attachments, stored as: uuid,uuid';
COMMENT ON COLUMN adi_character_message.is_ref_embedding IS 'Whether knowledge base embeddings are referenced';
COMMENT ON COLUMN adi_character_message.is_ref_graph IS 'Whether knowledge graph is referenced';
COMMENT ON COLUMN adi_character_message.is_ref_memory_embedding IS 'Whether memory embeddings are referenced';

CREATE TRIGGER trigger_character_message_update_time
    BEFORE UPDATE
    ON adi_character_message
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();

create table adi_character_message_ref_embedding
(
    id           bigserial primary key,
    message_id   bigint        default 0  not null,
    embedding_id varchar(36)   default '' not null,
    score        numeric(3, 2) default 0  not null,
    user_id      bigint        default 0  not null
);

comment on table adi_character_message_ref_embedding is '角色消息引用的知识库向量命中（溯源表）。embedding_id 指向 adi_knowledge_base_embedding[_<suffix>]。| Provenance of knowledge-base vector hits used by a character message. Sources adi_knowledge_base_embedding[_<suffix>]. Sibling tables: adi_character_message_ref_graph (KB graph hits), adi_character_message_ref_memory_embedding (character memory hits).';
comment on column adi_character_message_ref_embedding.message_id is 'adi_character_message.id this hit was used by';
comment on column adi_character_message_ref_embedding.embedding_id is 'UUID of the matched row in the KB vector store (adi_knowledge_base_embedding[_<suffix>])';
comment on column adi_character_message_ref_embedding.score is 'Similarity score returned by the vector store at retrieval time (0-1)';
comment on column adi_character_message_ref_embedding.user_id is 'Owner user id (denormalized from the message for fast filtering)';

create table adi_character_message_ref_graph
(
    id                     bigserial primary key,
    message_id             bigint default 0  not null,
    entities_from_question text   default '' not null, -- formerly graph_from_llm
    graph_from_store       text   default '' not null,
    user_id                bigint default 0  not null
);

comment on table adi_character_message_ref_graph is '角色消息引用的知识库图谱命中（溯源表）。每条消息一行（整张子图整体序列化为 JSON，不做边/点拆表）。来源：KB 图谱存储（Neo4j 或带 AGE 的 PgVector）。| Provenance of knowledge-base graph hits used by a character message. One row per message; the retrieved subgraph is stored as JSON, not normalized into edges. Source: KB graph store (Neo4j or PgVector with AGE). Sibling tables: adi_character_message_ref_embedding (KB vector hits), adi_character_message_ref_memory_embedding (character memory hits).';
comment on column adi_character_message_ref_graph.message_id is 'adi_character_message.id this subgraph was used by';
comment on column adi_character_message_ref_graph.entities_from_question is 'Vertex names extracted from the user question, comma-separated (e.g. "vertexName1,vertexName2")';
comment on column adi_character_message_ref_graph.graph_from_store is 'Retrieved subgraph serialized as JSON: {"vertices":[{"id":"111","name":"vertexName1"}],"edges":[{"id":"333","name":"edgeName1","start":"111","end":"222"}]}';
comment on column adi_character_message_ref_graph.user_id is 'Owner user id (denormalized from the message for fast filtering)';

create table adi_character_message_ref_memory_embedding
(
    id           bigserial primary key,
    message_id   bigint        default 0  not null,
    embedding_id varchar(36)   default '' not null,
    score        numeric(3, 2) default 0  not null,
    memory_type  smallint      default 1  not null,
    user_id      bigint        default 0  not null
);
comment on table adi_character_message_ref_memory_embedding is '角色消息引用的长期记忆命中（溯源表）。memory_type 列直接路由到对应的物理向量库（1=semantic、2=episodic、3=instruction），新增类型只能 append，不得复用或重排。姊妹表：adi_character_message_ref_embedding（KB 向量命中）、adi_character_message_ref_graph（KB 图谱命中）。 | Provenance of long-term memory hits used by a character message. The memory_type column routes each row to its physical vector store (1=semantic, 2=episodic, 3=instruction). Codes are append-only — never reuse or reorder. Sibling tables: adi_character_message_ref_embedding (KB vector hits), adi_character_message_ref_graph (KB graph hits).';
comment on column adi_character_message_ref_memory_embedding.message_id is 'adi_character_message.id this memory hit was used by';
comment on column adi_character_message_ref_memory_embedding.embedding_id is 'UUID of the matched row in the semantic / episodic / instruction memory vector store; pick the store via memory_type';
comment on column adi_character_message_ref_memory_embedding.score is 'Similarity score returned by the vector store at retrieval time (0-1)';
comment on column adi_character_message_ref_memory_embedding.memory_type is 'Routing code: 1=semantic, 2=episodic, 3=instruction';
comment on column adi_character_message_ref_memory_embedding.user_id is 'Owner user id (denormalized from the message for fast filtering)';

-- ============================================================
-- LLM Call Record: unified LLM call resource consumption tracking
-- ============================================================

CREATE TABLE adi_llm_call_record
(
    id             bigserial primary key,
    uuid           varchar(32)  not null default '',
    source_type    smallint     not null default 0,
    source_id      bigint       not null default 0,
    user_id        bigint       not null default 0,
    model_platform varchar(50)  not null default '',
    model_name     varchar(100) not null default '',
    input_tokens   integer      not null default 0,
    output_tokens  integer      not null default 0,
    duration       integer      not null default 0,
    request_time   timestamp    not null default CURRENT_TIMESTAMP,
    create_time    timestamp    not null default CURRENT_TIMESTAMP,
    update_time    timestamp    not null default CURRENT_TIMESTAMP,
    is_deleted     boolean      not null default false
);

CREATE INDEX idx_llm_call_record_source ON adi_llm_call_record(source_type, source_id);
CREATE INDEX idx_llm_call_record_user_id ON adi_llm_call_record(user_id);
CREATE INDEX idx_llm_call_record_request_time ON adi_llm_call_record(request_time);

COMMENT ON TABLE adi_llm_call_record IS 'Unified LLM call resource consumption tracking';
COMMENT ON COLUMN adi_llm_call_record.source_type IS 'Source type: 0=unknown 1=character_chat 2=knowledge_base_qa 3=knowledge_base_ingest 4=workflow_node 5=agent';
COMMENT ON COLUMN adi_llm_call_record.source_id IS 'Source record primary key';
COMMENT ON COLUMN adi_llm_call_record.user_id IS 'User ID';
COMMENT ON COLUMN adi_llm_call_record.model_platform IS 'Model platform name';
COMMENT ON COLUMN adi_llm_call_record.model_name IS 'Model name';
COMMENT ON COLUMN adi_llm_call_record.input_tokens IS 'Input token count';
COMMENT ON COLUMN adi_llm_call_record.output_tokens IS 'Output token count';
COMMENT ON COLUMN adi_llm_call_record.duration IS 'Call duration in ms';
COMMENT ON COLUMN adi_llm_call_record.request_time IS 'Request start time';

-- ============================================================
-- File & Prompt: file storage and prompt templates
-- ============================================================

CREATE TABLE adi_file
(
    id               bigserial primary key,
    name             varchar(120) default ''                not null,
    uuid             varchar(32)  default ''                not null,
    ext              varchar(36)  default ''                not null,
    user_id          bigint       default 0                 not null,
    path             varchar(250) default ''                not null,
    storage_location int          default 1                 not null,
    ref_count        integer      default 0                 not null,
    create_time      timestamp    default CURRENT_TIMESTAMP not null,
    update_time      timestamp    default CURRENT_TIMESTAMP not null,
    is_deleted       boolean      default false             not null,
    sha256           varchar(64)  default ''                not null
);

COMMENT ON TABLE adi_file IS 'File';
COMMENT ON COLUMN adi_file.name IS 'File name';
COMMENT ON COLUMN adi_file.uuid IS 'UUID of the file';
COMMENT ON COLUMN adi_file.ext IS 'File extension';
COMMENT ON COLUMN adi_file.user_id IS 'User ID, 0: System; Other: User';
COMMENT ON COLUMN adi_file.path IS 'File path or object name, e.g., https://*.png or 123.png (name in OSS bucket)';
COMMENT ON COLUMN adi_file.storage_location IS 'Storage Location: 1 - Local Storage, 2 - Alibaba Cloud OSS';
COMMENT ON COLUMN adi_file.ref_count IS 'The number of references to this file';
COMMENT ON COLUMN adi_file.create_time IS 'Creation time';
COMMENT ON COLUMN adi_file.update_time IS 'Last update time';
COMMENT ON COLUMN adi_file.is_deleted IS 'Whether the record is soft-deleted';
COMMENT ON COLUMN adi_file.sha256 IS 'Hash of the file';
CREATE TRIGGER trigger_file_update_time
    BEFORE UPDATE
    ON adi_file
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();

CREATE UNIQUE INDEX uk_file_uuid ON adi_file (uuid);

CREATE INDEX idx_file_sha256 ON adi_file (sha256);

CREATE INDEX idx_file_path ON adi_file (path);

CREATE TABLE adi_prompt
(
    id          bigserial primary key,
    user_id     bigint                 default 0                 not null,
    act         character varying(120) default ''                not null,
    prompt      text                                             not null,
    create_time timestamp              default CURRENT_TIMESTAMP not null,
    update_time timestamp              default CURRENT_TIMESTAMP not null,
    is_deleted  boolean                default false             not null
);

COMMENT ON TABLE adi_prompt IS 'Prompt template';

COMMENT ON COLUMN adi_prompt.user_id IS 'Owner user ID (0: system)';

COMMENT ON COLUMN adi_prompt.act IS 'Prompt title';

COMMENT ON COLUMN adi_prompt.prompt IS 'Prompt content';

COMMENT ON COLUMN adi_prompt.create_time IS 'Creation time';

COMMENT ON COLUMN adi_prompt.update_time IS 'Last update time';

COMMENT ON COLUMN adi_prompt.is_deleted IS 'Whether the record is soft-deleted';

CREATE TRIGGER trigger_prompt_update_time
    BEFORE UPDATE
    ON adi_prompt
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();

-- ============================================================
-- System Config & User: system configuration and user management
-- ============================================================

CREATE TABLE adi_sys_config
(
    id          bigserial primary key,
    name        character varying(100)  default ''             not null,
    value       character varying(1000) default ''             not null,
    create_time timestamp               default localtimestamp not null,
    update_time timestamp               default localtimestamp not null,
    is_deleted  boolean                 default false          not null
);

COMMENT ON TABLE adi_sys_config IS 'System configuration table';
COMMENT ON COLUMN adi_sys_config.name IS 'Configuration item name';
COMMENT ON COLUMN adi_sys_config.value IS 'Configuration item value';
COMMENT ON COLUMN adi_sys_config.create_time IS 'Creation time';
COMMENT ON COLUMN adi_sys_config.update_time IS 'Last update time';
COMMENT ON COLUMN adi_sys_config.is_deleted IS 'Whether the record is soft-deleted';

CREATE TRIGGER trigger_sys_config_update_time
    BEFORE UPDATE
    ON adi_sys_config
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();

CREATE TABLE adi_user
(
    id                              bigserial primary key,
    name                            character varying(45)  default ''                not null,
    password                        character varying(120) default ''                not null,
    uuid                            character varying(32)  default ''                not null,
    email                           character varying(120) default ''                not null,
    active_time                     timestamp,
    user_status                     smallint               default '1'::smallint     not null,
    is_admin                        boolean                default false             not null,
    quota_by_token_daily            integer                default 0                 not null,
    quota_by_token_monthly          integer                default 0                 not null,
    quota_by_request_daily          integer                default 0                 not null,
    quota_by_request_monthly        integer                default 0                 not null,
    quota_by_image_daily            integer                default 0                 not null,
    quota_by_image_monthly          integer                default 0                 not null,
    locale                          character varying(10)  default ''                not null,
    create_time                     timestamp              default CURRENT_TIMESTAMP not null,
    update_time                     timestamp              default CURRENT_TIMESTAMP not null,
    is_deleted                      boolean                default false             not null
);

COMMENT ON TABLE adi_user IS 'User table';
COMMENT ON COLUMN adi_user.name IS 'Username';
COMMENT ON COLUMN adi_user.password IS 'Password';
COMMENT ON COLUMN adi_user.uuid IS 'UUID of the user';
COMMENT ON COLUMN adi_user.email IS 'User email';
COMMENT ON COLUMN adi_user.active_time IS 'Activation time';
COMMENT ON COLUMN adi_user.create_time IS 'Creation time';
COMMENT ON COLUMN adi_user.update_time IS 'Last update time';
COMMENT ON COLUMN adi_user.user_status IS 'User status: 1=Pending verification, 2=Active, 3=Frozen';
COMMENT ON COLUMN adi_user.is_admin IS 'Whether the user is an admin';
COMMENT ON COLUMN adi_user.is_deleted IS 'Whether the record is soft-deleted';
COMMENT ON COLUMN adi_user.quota_by_token_daily IS 'Daily token quota';
COMMENT ON COLUMN adi_user.quota_by_token_monthly IS 'Monthly token quota';
COMMENT ON COLUMN adi_user.quota_by_request_daily IS 'Daily request quota';
COMMENT ON COLUMN adi_user.quota_by_request_monthly IS 'Monthly request quota';
COMMENT ON COLUMN adi_user.quota_by_image_daily IS 'Daily image quota';
COMMENT ON COLUMN adi_user.quota_by_image_monthly IS 'Monthly image quota';

CREATE TRIGGER trigger_user_update_time
    BEFORE UPDATE
    ON adi_user
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();

CREATE TABLE adi_user_day_cost
(
    id            bigserial primary key,
    user_id       bigint    default 0                 not null,
    day           integer   default 0                 not null,
    tokens        integer   default 0                 not null,
    draw_times    integer   default 0                 not null,
    request_times integer   default 0                 not null,
    is_free       boolean   default false             not null,
    create_time   timestamp default CURRENT_TIMESTAMP not null,
    update_time   timestamp default CURRENT_TIMESTAMP not null,
    is_deleted    boolean   default false             not null
);

COMMENT ON TABLE adi_user_day_cost IS 'User daily consumption table';
COMMENT ON COLUMN adi_user_day_cost.user_id IS 'User ID';
COMMENT ON COLUMN adi_user_day_cost.day IS 'Date as an 8-digit integer, e.g., 20230901';
COMMENT ON COLUMN adi_user_day_cost.request_times IS 'Number of requests';
COMMENT ON COLUMN adi_user_day_cost.tokens IS 'Number of tokens consumed';
COMMENT ON COLUMN adi_user_day_cost.is_free IS 'Whether this row tracks free model usage (true) or paid model usage (false)';
COMMENT ON COLUMN adi_user_day_cost.create_time IS 'Creation time';
COMMENT ON COLUMN adi_user_day_cost.update_time IS 'Last update time';
COMMENT ON COLUMN adi_user_day_cost.draw_times IS 'Number of images';

CREATE TRIGGER trigger_user_day_cost_update_time
    BEFORE UPDATE
    ON adi_user_day_cost
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();

CREATE TABLE adi_user_ext_api_key
(
    id            bigserial primary key,
    user_id       bigint        default 0                 not null,
    resource_type varchar(20)   default ''                not null,
    api_key_hash    varchar(64) default ''                not null,
    api_key       varchar(256)  default ''                not null,
    create_time   timestamp     default CURRENT_TIMESTAMP not null,
    update_time   timestamp     default CURRENT_TIMESTAMP not null,
    is_deleted    boolean       default false             not null
);

CREATE UNIQUE INDEX udx_user_resource_type
    ON adi_user_ext_api_key(user_id, resource_type)
    WHERE is_deleted = false;

CREATE INDEX idx_user_ext_api_key_hash ON adi_user_ext_api_key (api_key_hash);

COMMENT ON TABLE adi_user_ext_api_key IS 'User-level External API Key';
COMMENT ON COLUMN adi_user_ext_api_key.user_id IS 'User ID';
COMMENT ON COLUMN adi_user_ext_api_key.resource_type IS 'Resource type: draw, mcp';
COMMENT ON COLUMN adi_user_ext_api_key.api_key IS 'Encrypted External API Key';
COMMENT ON COLUMN adi_user_ext_api_key.api_key_hash IS 'SHA-256 hex of the plaintext API key, for exact-match validation lookups';

CREATE TRIGGER trigger_user_ext_api_key_update_time
    BEFORE UPDATE
    ON adi_user_ext_api_key
    FOR EACH ROW
EXECUTE PROCEDURE update_modified_column();

-- ============================================================
-- Knowledge Base: RAG with vector and graph search
-- ============================================================

create table adi_knowledge_base
(
    id                     bigserial primary key,
    uuid                   varchar(32)   default ''                not null,
    title                  varchar(250)  default ''                not null,
    remark                 text          default ''                not null,
    is_public              boolean       default false             not null,
    is_strict              boolean       default true              not null,
    ingest_max_overlap_size int          default 0                 not null,
    ingest_split_strategy  varchar(20)   default 'recursive'       not null,
    ingest_max_segment_size int          default 1000              not null,
    ingest_custom_separator varchar(100) default ''                not null,
    ingest_model_name      varchar(45)   default ''                not null,
    ingest_model_id        bigint        default 0                 not null,
    ingest_token_estimator varchar(45)   default ''                not null,
    ingest_embedding_model varchar(45)   default ''                not null,
    retrieve_max_results   int           default 3                 not null,
    retrieve_min_score     numeric(2, 1) default 0.6               not null,
    query_llm_temperature  numeric(2, 1) default 0.7               not null,
    query_system_message   varchar(1000) default ''                not null,
    owner_id               bigint        default 0                 not null,
    owner_uuid             varchar(32)   default ''                not null,
    owner_name             varchar(45)   default ''                not null,
    star_count             int           default 0                 not null,
    item_count             int           default 0                 not null,
    embedding_count        int           default 0                 not null,
    api_key_hash    varchar(64) default ''                not null,
    api_key                varchar(200)  default ''                not null,
    create_time            timestamp     default CURRENT_TIMESTAMP not null,
    update_time            timestamp     default CURRENT_TIMESTAMP not null,
    is_deleted             boolean       default false             not null
);

comment on table adi_knowledge_base is 'Knowledge Base';
comment on column adi_knowledge_base.title is 'Knowledge Base Title';
comment on column adi_knowledge_base.remark is 'Knowledge Base Description';
comment on column adi_knowledge_base.is_public is 'Is Public';
comment on column adi_knowledge_base.is_strict is 'Strict mode: return no answer if no results found in knowledge base; Non-strict: fall back to LLM if no results';
comment on column adi_knowledge_base.ingest_max_overlap_size is 'Max overlap (in tokens) between adjacent segments when chunking documents';
comment on column adi_knowledge_base.ingest_split_strategy is 'Split strategy: one of recursive/paragraph/line/sentence/custom';
comment on column adi_knowledge_base.ingest_max_segment_size is 'Max segment size in tokens when chunking documents';
comment on column adi_knowledge_base.ingest_custom_separator is 'Custom separator for splitting, only used when strategy is custom';
comment on column adi_knowledge_base.ingest_model_name is 'LLM used for graph extraction, Q&A-pair generation and query-time entity extraction for graph retrieval; defaults to first available LLM';
comment on column adi_knowledge_base.ingest_model_id is 'LLM ID for graph extraction, Q&A-pair generation and query-time entity extraction; defaults to first available LLM';
comment on column adi_knowledge_base.ingest_token_estimator is 'Token count estimator, default is OpenAiTokenizer';
comment on column adi_knowledge_base.ingest_embedding_model is 'Embedding model for document embedding, default is all-minilm-l6-v2';
comment on column adi_knowledge_base.retrieve_max_results is 'Max number of recall vectors, 0 means auto-adjust based on model context window';
comment on column adi_knowledge_base.retrieve_min_score is 'Min score for vector search hits, 0 means use default';
comment on column adi_knowledge_base.query_llm_temperature is 'LLM response creativity/randomness specified during user query';
COMMENT ON COLUMN adi_knowledge_base.query_system_message IS 'System message for LLM';
comment on column adi_knowledge_base.star_count is 'Number of Likes';
comment on column adi_knowledge_base.item_count is 'Number of Knowledge Items';
comment on column adi_knowledge_base.embedding_count is 'Number of embeddings';
comment on column adi_knowledge_base.owner_id is 'Owner ID';
comment on column adi_knowledge_base.owner_uuid is 'Owner UUID';
comment on column adi_knowledge_base.owner_name is 'Owner Name';
comment on column adi_knowledge_base.create_time is 'Creation time';
comment on column adi_knowledge_base.update_time is 'Last update time';
comment on column adi_knowledge_base.is_deleted is 'Whether the record is soft-deleted';
comment on column adi_knowledge_base.api_key is 'API key for external system integration (AES encrypted)';
comment on column adi_knowledge_base.api_key_hash is 'SHA-256 hex of the plaintext API key, for exact-match validation lookups';
CREATE INDEX idx_knowledge_base_api_key_hash ON adi_knowledge_base (api_key_hash);

create trigger trigger_kb_update_time
    before update
    on adi_knowledge_base
    for each row
execute procedure update_modified_column();

create table adi_document
(
    id                           bigserial primary key,
    uuid                         varchar(32)  default ''                not null,
    kb_id                        bigint       default 0                 not null,
    kb_uuid                      varchar(32)  default ''                not null,
    source_file_id               bigint       default 0                 not null,
    title                        varchar(250) default ''                not null,
    brief                        varchar(250) default ''                not null,
    remark                       text         default ''                not null,
    segment_mode                 varchar(20)  default 'text'            not null,
    embedding_status             int          default 1                 not null,
    embedding_status_change_time timestamp    default CURRENT_TIMESTAMP not null,
    graphical_status             int          default 1                 not null,
    graphical_status_change_time timestamp    default CURRENT_TIMESTAMP not null,
    embedding_hit_count          int          default 0                 not null,
    graph_hit_count              int          default 0                 not null,
    word_count                   int          GENERATED ALWAYS AS (char_length(remark)) STORED not null,
    is_enabled                   boolean      default true              not null,
    enabled_change_time          timestamp    default CURRENT_TIMESTAMP not null,
    index_version                int          default 0                 not null,
    child_max_chunk_size         int          default 200               not null,
    ingest_split_strategy        varchar(20)  default ''                not null,
    ingest_max_segment_size      int          default -1               not null,
    ingest_max_overlap_size      int          default -1               not null,
    ingest_custom_separator      varchar(100) default ''                not null,
    fail_reason                  varchar(500) default ''                not null,
    create_time                  timestamp    default CURRENT_TIMESTAMP not null,
    update_time                  timestamp    default CURRENT_TIMESTAMP not null,
    is_deleted                   boolean      default false             not null
);

comment on table adi_document is 'Knowledge Base Document';
comment on column adi_document.kb_id is 'Knowledge Base ID';
comment on column adi_document.source_file_id is 'Source File ID';
comment on column adi_document.title is 'Document Title';
comment on column adi_document.brief is 'Short summary of the document';
comment on column adi_document.remark is 'Document Content';
comment on column adi_document.segment_mode is 'Segment mode of this document: text | qa | parent_child. text: segments are plain text chunks (vectorized). qa: document_segment rows are answers (not vectorized), questions live in adi_document_segment_question (vectorized). parent_child: document_segment rows are parent chunks (not vectorized), child chunks live in adi_document_segment_child_chunk (vectorized)';
comment on column adi_document.embedding_status is 'Embedding status: 1=Not embedded, 2=Embedding, 3=Embedded, 4=Failed';
comment on column adi_document.embedding_status_change_time is 'Time when the embedding status last changed';
comment on column adi_document.graphical_status is 'Graph (knowledge graph) build status: 1=Not built, 2=Building, 3=Built, 4=Failed';
comment on column adi_document.graphical_status_change_time is 'Time when the graph build status last changed';
comment on column adi_document.embedding_hit_count is 'Number of times this document was recalled via vector (embedding) retrieval';
comment on column adi_document.graph_hit_count is 'Number of times this document was recalled via graph retrieval';
comment on column adi_document.word_count is 'Character count of the document content';
comment on column adi_document.is_enabled is 'Whether the document is enabled for retrieval (false = its segments are excluded from vector/graph search)';
comment on column adi_document.enabled_change_time is 'Time when the enabled flag last changed';
comment on column adi_document.index_version is 'Generation of indexed artifacts built from this document; +1 on remark / segment_mode / split-param change (knowledge base defaults and document overrides; title and other metadata excluded). Index tasks snapshot it for staleness detection and merge-debounce';
comment on column adi_document.child_max_chunk_size is 'Parent-child mode: max child chunk size in tokens; document-level, applies to this document only';
comment on column adi_document.ingest_split_strategy is 'Document-level split-strategy override: empty = follow the knowledge base default; one of recursive/paragraph/line/sentence/custom';
comment on column adi_document.ingest_max_segment_size is 'Document-level max segment size override in tokens: -1 = follow the knowledge base default';
comment on column adi_document.ingest_max_overlap_size is 'Document-level max overlap override in tokens: -1 = follow the knowledge base default; 0 = no overlap';
comment on column adi_document.ingest_custom_separator is 'Document-level custom separator override, only used when the effective strategy is custom; empty = follow the knowledge base default';
comment on column adi_document.fail_reason is 'Failure reason of the latest failed async pipeline on this document (embedding task, graph task or QA generation), prefixed with the failing stage (vectorize: / graph: / qa_generate:); empty when not failed, cleared on success/retry';
comment on column adi_document.create_time is 'Creation time';
comment on column adi_document.update_time is 'Last update time';
comment on column adi_document.is_deleted is 'Whether the record is soft-deleted';

create trigger trigger_document_update_time
    before update
    on adi_document
    for each row
execute procedure update_modified_column();

-- Single source of truth for segment content:
--   * text mode    -> one row per chunk; content = chunk text; embedding_id NOT NULL (vectorized)
--   * qa mode      -> one row per answer; content = answer text; embedding_id NULL
--                     (questions are vectorized, stored in adi_document_segment_question)
--   * parent_child -> one row per parent chunk; content = parent text; embedding_id NULL
--                     (child chunks are vectorized, stored in adi_document_segment_child_chunk)
create table adi_document_segment
(
    id           bigserial primary key,
    uuid         varchar(32) default ''                 not null,
    kb_uuid      varchar(32) default ''                 not null,
    doc_uuid     varchar(32) default ''                 not null,
    position     int         default 0                  not null,
    content      text                                    not null,
    word_count   int         GENERATED ALWAYS AS (char_length(content)) STORED not null,
    hit_count    int         default 0                  not null,
    embedding_id varchar(64),
    source       varchar(20) default 'doc'              not null,
    is_enabled          boolean   default true                not null,
    enabled_change_time timestamp default CURRENT_TIMESTAMP  not null,
    embedding_status    int       default 3                   not null,
    graphical_status    int       default 3                   not null,
    fail_reason         varchar(500) default ''               not null,
    index_version       int       default 0                   not null,
    create_time  timestamp   default CURRENT_TIMESTAMP  not null,
    update_time  timestamp   default CURRENT_TIMESTAMP  not null,
    is_deleted   boolean     default false              not null
);

comment on table adi_document_segment is 'Document Segment (text chunk / QA answer / parent-child parent chunk) - single source of truth for segment content and metadata';
comment on column adi_document_segment.uuid is 'Segment UUID (also used as graph textSegmentId when the segment is graph-indexed)';
comment on column adi_document_segment.kb_uuid is 'Knowledge Base UUID';
comment on column adi_document_segment.doc_uuid is 'Document UUID (adi_document.uuid)';
comment on column adi_document_segment.position is 'Zero-based order of the segment inside the document';
comment on column adi_document_segment.content is 'text: chunk text / qa: answer text / parent_child: parent chunk text (the content returned to the LLM after retrieval expansion)';
comment on column adi_document_segment.word_count is 'Character count of the content';
comment on column adi_document_segment.hit_count is 'text: direct hits; qa/parent_child: propagated +1 when a linked question/child chunk is hit';
comment on column adi_document_segment.embedding_id is 'Vector store entry id; NOT NULL only in text mode (answers and parent chunks are not vectorized)';
comment on column adi_document_segment.source is 'Origin of the segment: doc (from document ingestion) | manual (created manually) | annotation (reserved for the future annotation feature)';
comment on column adi_document_segment.create_time is 'Creation time';
comment on column adi_document_segment.update_time is 'Last update time';
comment on column adi_document_segment.is_deleted is 'Whether the record is soft-deleted';
comment on column adi_document_segment.is_enabled is 'Whether this segment is enabled for retrieval (false = its vector & graph data has been deleted; enabling re-generates them)';
comment on column adi_document_segment.enabled_change_time is 'Time when the enabled flag last changed';
comment on column adi_document_segment.embedding_status is 'Rebuild status of this segment''s vector data (segment-level, used by enable-segment async rebuild): 1=none (disabled), 2=rebuilding, 3=ready, 4=failed. Legacy rows default to 3';
comment on column adi_document_segment.graphical_status is 'Rebuild status of this segment''s graph data (segment-level, used by enable-segment async rebuild): 1=none (disabled), 2=rebuilding, 3=ready, 4=failed. Legacy rows default to 3';
comment on column adi_document_segment.fail_reason is 'Failure reason of the latest failed async pipeline on this segment (embedding or graph rebuild), prefixed with the failing stage (vectorize: / graph:); empty when not failed, cleared on success/retry';
comment on column adi_document_segment.index_version is 'Generation of indexed artifacts built from this segment; +1 on segment content edit. Segment-level index tasks snapshot it for staleness detection';

create unique index uk_document_segment_uuid on adi_document_segment (uuid);
create index idx_document_segment_doc on adi_document_segment (doc_uuid, position);
create index idx_document_segment_embedding on adi_document_segment (embedding_id);
create index idx_document_segment_kb on adi_document_segment (kb_uuid);

create trigger trigger_document_segment_update_time
    before update
    on adi_document_segment
    for each row
execute procedure update_modified_column();

create table adi_document_segment_question
(
    id                bigserial primary key,
    uuid              varchar(32) default ''                 not null,
    kb_uuid           varchar(32) default ''                 not null,
    doc_uuid          varchar(32) default ''                 not null,
    answer_segment_id bigint      default 0                  not null,
    position          int         default 0                  not null,
    content           text                                    not null,
    word_count        int         GENERATED ALWAYS AS (char_length(content)) STORED not null,
    hit_count         int         default 0                  not null,
    embedding_id      varchar(64),
    create_time       timestamp   default CURRENT_TIMESTAMP  not null,
    update_time       timestamp   default CURRENT_TIMESTAMP  not null,
    is_deleted        boolean     default false              not null
);

comment on table adi_document_segment_question is 'QA-mode question of a document segment; the question text is vectorized, the answer lives in adi_document_segment';
comment on column adi_document_segment_question.uuid is 'Question UUID';
comment on column adi_document_segment_question.kb_uuid is 'Knowledge Base UUID';
comment on column adi_document_segment_question.doc_uuid is 'Document UUID (adi_document.uuid)';
comment on column adi_document_segment_question.answer_segment_id is 'Answer segment id (adi_document_segment.id); multiple questions may point to the same answer';
comment on column adi_document_segment_question.position is 'Zero-based order of the question within its answer segment';
comment on column adi_document_segment_question.content is 'Question original text (this is the content that gets vectorized)';
comment on column adi_document_segment_question.word_count is 'Character count of the question';
comment on column adi_document_segment_question.hit_count is 'Number of times this question was hit by vector retrieval';
comment on column adi_document_segment_question.embedding_id is 'Vector store entry id';
comment on column adi_document_segment_question.create_time is 'Creation time';
comment on column adi_document_segment_question.update_time is 'Last update time';
comment on column adi_document_segment_question.is_deleted is 'Whether the record is soft-deleted';

create unique index uk_document_segment_question_uuid on adi_document_segment_question (uuid);
create index idx_document_segment_question_answer on adi_document_segment_question (answer_segment_id, position);
create index idx_document_segment_question_doc on adi_document_segment_question (doc_uuid);
create index idx_document_segment_question_embedding on adi_document_segment_question (embedding_id);

create trigger trigger_document_segment_question_update_time
    before update
    on adi_document_segment_question
    for each row
execute procedure update_modified_column();

create table adi_document_segment_child_chunk
(
    id                bigserial primary key,
    uuid              varchar(32) default ''                 not null,
    kb_uuid           varchar(32) default ''                 not null,
    doc_uuid          varchar(32) default ''                 not null,
    parent_segment_id bigint      default 0                  not null,
    position          int         default 0                  not null,
    content           text                                    not null,
    word_count        int         GENERATED ALWAYS AS (char_length(content)) STORED not null,
    hit_count         int         default 0                  not null,
    embedding_id      varchar(64),
    create_time       timestamp   default CURRENT_TIMESTAMP  not null,
    update_time       timestamp   default CURRENT_TIMESTAMP  not null,
    is_deleted        boolean     default false              not null
);

comment on table adi_document_segment_child_chunk is 'Parent-child mode child chunk of a document segment; the child text is vectorized, the parent lives in adi_document_segment';
comment on column adi_document_segment_child_chunk.uuid is 'Child chunk UUID';
comment on column adi_document_segment_child_chunk.kb_uuid is 'Knowledge Base UUID';
comment on column adi_document_segment_child_chunk.doc_uuid is 'Document UUID (adi_document.uuid)';
comment on column adi_document_segment_child_chunk.parent_segment_id is 'Parent segment id (adi_document_segment.id); multiple children belong to one parent';
comment on column adi_document_segment_child_chunk.position is 'Zero-based order of the child chunk within its parent segment';
comment on column adi_document_segment_child_chunk.content is 'Child chunk original text (this is the content that gets vectorized)';
comment on column adi_document_segment_child_chunk.word_count is 'Character count of the child chunk';
comment on column adi_document_segment_child_chunk.hit_count is 'Number of times this child chunk was hit by vector retrieval';
comment on column adi_document_segment_child_chunk.embedding_id is 'Vector store entry id';
comment on column adi_document_segment_child_chunk.create_time is 'Creation time';
comment on column adi_document_segment_child_chunk.update_time is 'Last update time';
comment on column adi_document_segment_child_chunk.is_deleted is 'Whether the record is soft-deleted';

create unique index uk_document_segment_child_chunk_uuid on adi_document_segment_child_chunk (uuid);
create index idx_document_segment_child_chunk_parent on adi_document_segment_child_chunk (parent_segment_id, position);
create index idx_document_segment_child_chunk_doc on adi_document_segment_child_chunk (doc_uuid);
create index idx_document_segment_child_chunk_embedding on adi_document_segment_child_chunk (embedding_id);

create trigger trigger_document_segment_child_chunk_update_time
    before update
    on adi_document_segment_child_chunk
    for each row
execute procedure update_modified_column();

create table adi_knowledge_base_star
(
    id          bigserial primary key,
    kb_id       bigint      default 0                 not null,
    kb_uuid     varchar(32) default ''                not null,
    user_id     bigint      default '0'               not null,
    user_uuid   varchar(32) default ''                not null,
    create_time timestamp   default CURRENT_TIMESTAMP not null,
    update_time timestamp   default CURRENT_TIMESTAMP not null,
    is_deleted  boolean     default false             not null,
    UNIQUE (kb_id, user_id)
);

comment on table adi_knowledge_base_star is 'Knowledge Base - Like Records';
comment on column adi_knowledge_base_star.kb_id is 'adi_knowledge_base id';
comment on column adi_knowledge_base_star.kb_uuid is 'adi_knowledge_base uuid';
comment on column adi_knowledge_base_star.user_id is 'adi_user id';
comment on column adi_knowledge_base_star.user_uuid is 'adi_user uuid';
comment on column adi_knowledge_base_star.create_time is 'Creation time';
comment on column adi_knowledge_base_star.update_time is 'Last update time';
comment on column adi_knowledge_base_star.is_deleted is 'Whether the record is soft-deleted';

create trigger trigger_kb_star_update_time
    before update
    on adi_knowledge_base_star
    for each row
execute procedure update_modified_column();

create table adi_knowledge_base_message
(
    id              bigserial primary key,
    uuid            varchar(32)   default ''                not null,
    kb_id           bigint        default 0                 not null,
    kb_uuid         varchar(32)   default ''                not null,
    question        varchar(1000) default ''                not null,
    prompt          text          default ''                not null,
    answer          text          default ''                not null,
    source_file_ids varchar(500)  default ''                not null,
    user_id         bigint        default 0                 not null,
    ai_model_id     bigint        default 0                 not null,
    create_time     timestamp     default CURRENT_TIMESTAMP not null,
    update_time     timestamp     default CURRENT_TIMESTAMP not null,
    is_deleted      boolean       default false             not null
);

comment on table adi_knowledge_base_message is 'Knowledge Base - Messages';
comment on column adi_knowledge_base_message.kb_id is 'adi_knowledge_base ID';
comment on column adi_knowledge_base_message.kb_uuid is 'adi_knowledge_base UUID';
comment on column adi_knowledge_base_message.question is 'User''s original question';
comment on column adi_knowledge_base_message.prompt is 'Prompt provided to LLM';
comment on column adi_knowledge_base_message.answer is 'Answer';
comment on column adi_knowledge_base_message.source_file_ids is 'Source file IDs, separated by commas';
comment on column adi_knowledge_base_message.user_id is 'User ID of the questioner';
comment on column adi_knowledge_base_message.create_time is 'Creation time';
comment on column adi_knowledge_base_message.update_time is 'Last update time';
comment on column adi_knowledge_base_message.is_deleted is 'Whether the record is soft-deleted';

create trigger trigger_kb_message_update_time
    before update
    on adi_knowledge_base_message
    for each row
execute procedure update_modified_column();

create table adi_knowledge_base_message_ref_embedding
(
    id           bigserial primary key,
    message_id bigint        default 0  not null,
    embedding_id varchar(36)   default '' not null,
    score        numeric(3, 2) default 0  not null,
    user_id      bigint        default 0  not null
);

comment on table adi_knowledge_base_message_ref_embedding is 'Knowledge Base - Messages - Embedding References';
comment on column adi_knowledge_base_message_ref_embedding.message_id is 'adi_knowledge_base_message ID';
comment on column adi_knowledge_base_message_ref_embedding.embedding_id is 'adi_knowledge_base_embedding UUID';
comment on column adi_knowledge_base_message_ref_embedding.score is 'Similarity score';
comment on column adi_knowledge_base_message_ref_embedding.user_id is 'User ID';

-- Graph RAG
create table adi_knowledge_base_graph_segment
(
    id           bigserial primary key,
    uuid         varchar(32) default ''                not null,
    kb_uuid      varchar(32) default ''                not null,
    kb_item_uuid varchar(32) default ''                not null,
    remark       text        default ''                not null,
    user_id      bigint      default 0                 not null,
    create_time  timestamp   default CURRENT_TIMESTAMP not null,
    update_time  timestamp   default CURRENT_TIMESTAMP not null,
    is_deleted   boolean     default false             not null
);

comment on table adi_knowledge_base_graph_segment is 'Knowledge Base - Graph Segment';
comment on column adi_knowledge_base_graph_segment.uuid is 'Unique identifier';
comment on column adi_knowledge_base_graph_segment.kb_uuid is 'adi_knowledge_base UUID';
comment on column adi_knowledge_base_graph_segment.kb_item_uuid is 'adi_document UUID';
comment on column adi_knowledge_base_graph_segment.remark is 'Content';
comment on column adi_knowledge_base_graph_segment.user_id is 'adi_user ID';
comment on column adi_knowledge_base_graph_segment.create_time is 'Creation time';
comment on column adi_knowledge_base_graph_segment.update_time is 'Last update time';
comment on column adi_knowledge_base_graph_segment.is_deleted is 'Whether the record is soft-deleted';

create trigger trigger_kb_graph_segment_update_time
    before update
    on adi_knowledge_base_graph_segment
    for each row
execute procedure update_modified_column();

create table adi_knowledge_base_message_ref_graph
(
    id                     bigserial primary key,
    message_id           bigint default 0  not null,
    entities_from_question text   default '' not null, -- formerly graph_from_llm
    graph_from_store       text   default '' not null,
    user_id                bigint default 0  not null
);

comment on table adi_knowledge_base_message_ref_graph is 'Knowledge Base - Messages - Graph References';
comment on column adi_knowledge_base_message_ref_graph.message_id is 'adi_knowledge_base_message ID';
comment on column adi_knowledge_base_message_ref_graph.entities_from_question is 'Graph parsed by LLM: vertexName1,vertexName2';
comment on column adi_knowledge_base_message_ref_graph.graph_from_store is 'Graph retrieved from graph database: {vertices:[{id:"111",name:"vertexName1"},{id:"222",name:"vertexName2"}],edges:[{id:"333",name:"edgeName1",start:"111",end:"222"}]';
comment on column adi_knowledge_base_message_ref_graph.user_id is 'adi_user ID';

-- ============================================================
-- Workflow: workflow definitions, components, runtime
-- ============================================================
create table adi_workflow_component
(
    id            bigserial primary key,
    uuid          varchar(32)  default ''                not null,
    name          varchar(32)  default ''                not null,
    title         varchar(100) default ''                not null,
    remark        text         default ''                not null,
    display_order int          default 0                 not null,
    is_enable     boolean      default false             not null,
    component_config jsonb     default '{}'              not null,
    create_time   timestamp    default CURRENT_TIMESTAMP not null,
    update_time   timestamp    default CURRENT_TIMESTAMP not null,
    is_deleted    boolean      default false             not null,
    constraint uk_workflow_component_name unique (name, is_deleted)
);
create trigger trigger_workflow_component
    before update
    on adi_workflow_component
    for each row
execute procedure update_modified_column();

-- Workflow Definition (User-defined Workflow)
create table adi_workflow
(
    id          bigserial primary key,
    uuid        varchar(32)  default ''                not null,
    title       varchar(100) default ''                not null,
    remark      text         default ''                not null,
    user_id     bigint       default 0                 not null,
    is_public   boolean      default false             not null,
    is_enable   boolean      default true              not null,
    api_key_hash    varchar(64) default ''                not null,
    api_key     varchar(200) default ''                not null,
    create_time timestamp    default CURRENT_TIMESTAMP not null,
    update_time timestamp    default CURRENT_TIMESTAMP not null,
    is_deleted  boolean      default false             not null
);
-- definition
-- template
comment on table adi_workflow is 'Workflow Definition (User-defined Workflow)';
comment on column adi_workflow.api_key is 'API key for external system integration (AES encrypted)';
comment on column adi_workflow.api_key_hash is 'SHA-256 hex of the plaintext API key, for exact-match validation lookups';
CREATE INDEX idx_workflow_api_key_hash ON adi_workflow (api_key_hash);
create trigger trigger_workflow
    before update
    on adi_workflow
    for each row
execute procedure update_modified_column();

create table adi_workflow_node
(
    id                    bigserial primary key,
    uuid                  varchar(32)      default ''                not null,
    workflow_id           bigint           default 0                 not null,
    workflow_component_id bigint           default 0                 not null,
    user_id               bigint           default 0                 not null,
    title                 varchar(100)     default ''                not null,
    remark                varchar(500)     default ''                not null,
    input_config          jsonb            default '{}'              not null,
    node_config           jsonb            default '{}'              not null,
    position_x            double precision default 0                 not null,
    position_y            double precision default 0                 not null,
    create_time           timestamp        default CURRENT_TIMESTAMP not null,
    update_time           timestamp        default CURRENT_TIMESTAMP not null,
    is_deleted            boolean          default false             not null
);
comment on table adi_workflow_node is 'Node of Workflow Definition';
comment on column adi_workflow_node.input_config is '{"params":[{"name":"user_define_param01","type":"string"}]}';
comment on column adi_workflow_node.node_config is '{"params":[{"prompt":"Summarize the following content:{user_define_param01}"}]}';
create trigger trigger_workflow_node
    before update
    on adi_workflow_node
    for each row
execute procedure update_modified_column();

create table adi_workflow_edge
(
    id               bigserial primary key,
    uuid             varchar(32) default ''                not null,
    workflow_id      bigint      default 0                 not null,
    source_node_uuid varchar(32) default ''                not null,
    source_handle    varchar(32) default ''                not null,
    target_node_uuid varchar(32) default ''                not null,
    create_time      timestamp   default CURRENT_TIMESTAMP not null,
    update_time      timestamp   default CURRENT_TIMESTAMP not null,
    is_deleted       boolean     default false             not null
);
create trigger trigger_workflow_edge
    before update
    on adi_workflow_edge
    for each row
execute procedure update_modified_column();

-- Workflow Runtime
create table adi_workflow_runtime
(
    id            bigserial primary key,
    uuid          varchar(32)  default ''                not null,
    user_id       bigint       default 0                 not null,
    workflow_id   bigint       default 0                 not null,
    input         jsonb        default '{}'              not null,
    output        jsonb        default '{}'              not null,
    status        smallint     default 1                 not null,
    status_remark varchar(250) default ''                not null,
    input_tokens  int          default 0                 not null,
    output_tokens int          default 0                 not null,
    duration      int          default 0                 not null,
    checkpoint    bytea,
    create_time   timestamp    default CURRENT_TIMESTAMP not null,
    update_time   timestamp    default CURRENT_TIMESTAMP not null,
    is_deleted    boolean      default false            not null
);
COMMENT ON COLUMN adi_workflow_runtime.input IS '{"userInput01":"text01","userInput02":true,"userInput03":10,"userInput04":["selectedA","selectedB"],"userInput05":["https://a.com/a.xlxs","https://a.com/b.png"]}';
COMMENT ON COLUMN adi_workflow_runtime.status IS 'Execution status: 1=Ready, 2=In progress, 3=Success, 4=Failed, 5=Waiting input';
COMMENT ON COLUMN adi_workflow_runtime.status_remark IS 'Status remark';
COMMENT ON COLUMN adi_workflow_runtime.input_tokens IS 'Total input tokens aggregated from LLM-typed nodes (terminal snapshot, written at success / fail / waiting_input)';
COMMENT ON COLUMN adi_workflow_runtime.output_tokens IS 'Total output tokens aggregated from LLM-typed nodes (terminal snapshot, written at success / fail / waiting_input)';
COMMENT ON COLUMN adi_workflow_runtime.duration IS 'Total run duration in milliseconds aggregated from all nodes (terminal snapshot)';
COMMENT ON COLUMN adi_workflow_runtime.checkpoint IS 'Serialized langgraph4j checkpoint captured at human-feedback interruption; non-NULL only while status = 5 (waiting_input). Written by the same UPDATE that sets waiting_input; cleared at terminal status / timeout expiry';
create trigger trigger_workflow_runtime
    before update
    on adi_workflow_runtime
    for each row
execute procedure update_modified_column();

-- Workflow Runtime - Node
create table adi_workflow_runtime_node
(
    id                  bigserial primary key,
    uuid                varchar(32)  default ''                not null,
    user_id             bigint       default 0                 not null,
    workflow_runtime_id bigint       default 0                 not null,
    node_id             bigint       default 0                 not null,
    input               jsonb        default '{}'              not null,
    output              jsonb        default '{}'              not null,
    status              smallint     default 1                 not null,
    status_remark       varchar(250) default ''                not null,
    duration            int          default 0                 not null,
    metadata            jsonb        default '{}'              not null,
    create_time         timestamp    default CURRENT_TIMESTAMP not null,
    update_time         timestamp    default CURRENT_TIMESTAMP not null,
    is_deleted          boolean      default false             not null
);
COMMENT ON COLUMN adi_workflow_runtime_node.status IS 'Execution status: 1=In progress, 2=Failed, 3=Success';
COMMENT ON COLUMN adi_workflow_runtime_node.status_remark IS 'Status remark';
create trigger trigger_workflow_runtime_node
    before update
    on adi_workflow_runtime_node
    for each row
execute procedure update_modified_column();

COMMENT ON COLUMN adi_workflow_runtime_node.duration IS 'Node execution duration in ms';
COMMENT ON COLUMN adi_workflow_runtime_node.metadata IS 'Per-node-type runtime metadata as JSON: token usage for LLM nodes, HTTP status code for HTTP nodes, search result counts for search nodes, etc.';

-- ============================================================
-- MCP: model context protocol services
-- ============================================================

create table adi_mcp
(
    id                           bigserial primary key,
    uuid                         varchar(32)   default ''                not null,
    title                        varchar(100)  default ''                not null,
    transport_type               varchar(25)   default ''                not null,
    sse_url                      varchar(250)  default ''                not null,
    sse_timeout                  int           default 0                 not null,
    stdio_command                varchar(200)  default ''                not null,
    stdio_arg                    varchar(1024) default ''                not null,
    preset_params                jsonb         default '[]'              not null,
    customized_param_definitions jsonb         default '[]'              not null,
    install_type                 varchar(25)   default ''                not null,
    website                      varchar(250)  default ''                not null,
    remark                       text          default ''                not null,
    is_enable                    boolean       default false             not null,
    create_time                  timestamp     default CURRENT_TIMESTAMP not null,
    update_time                  timestamp     default CURRENT_TIMESTAMP not null,
    is_deleted                   boolean       default false             not null
);
COMMENT ON TABLE adi_mcp is 'MCP server template';
COMMENT ON COLUMN adi_mcp.transport_type IS 'Transport type: sse, streamable_http, stdio';
COMMENT ON COLUMN adi_mcp.preset_params IS 'Admin-preset parameters, e.g., [{"name":"BAIDU_MAP_API_KEY","title":"Baidu Map Service","value":"111111","require_encrypt":true,"encrypted":true}]';
COMMENT ON COLUMN adi_mcp.customized_param_definitions IS 'User-configurable parameter definitions, merged with preset_params at runtime, e.g., [{"name":"GITHUB_TOKEN","title":"GitHub access token","require_encrypt":true}]';
COMMENT ON COLUMN adi_mcp.install_type IS 'Installation type: docker, local, remote, wasm';
COMMENT ON COLUMN adi_mcp.remark IS 'Supports markdown format';
COMMENT ON COLUMN adi_mcp.website IS 'Official website';

create trigger trigger_mcp
    before update
    on adi_mcp
    for each row
execute procedure update_modified_column();

create table adi_user_mcp
(
    id                    bigserial primary key,
    uuid                  varchar(32) default ''                not null,
    user_id               bigint      default 0                 not null,
    mcp_id                bigint      default 0                 not null,
    mcp_customized_params jsonb       default '[]'              not null,
    is_enable             boolean     default false             not null,
    create_time           timestamp   default CURRENT_TIMESTAMP not null,
    update_time           timestamp   default CURRENT_TIMESTAMP not null,
    is_deleted            boolean     default false             not null
);
comment on table adi_user_mcp is 'User-enabled MCP server and configuration';
COMMENT ON COLUMN adi_user_mcp.mcp_customized_params IS 'User-defined MCP variables matching adi_mcp.customized_param_definitions, e.g., [{"name":"BAIDU_MAP_API_KEY","value":"111111","encrypted":true}]';

create trigger trigger_user_mcp
    before update
    on adi_user_mcp
    for each row
execute procedure update_modified_column();

-- ============================================================
-- Graph Provenance & Index Task: segment-level graph lineage and async index tasks
-- ============================================================

create table adi_document_graph_vertex
(
    id           bigserial primary key,
    kb_uuid      varchar(32)               not null,
    doc_uuid     varchar(32)               not null,
    segment_uuid varchar(32)               not null,
    name         varchar(256)              not null,
    entity_type  varchar(64) default ''    not null,
    description  text        default ''    not null,
    create_time  timestamp   default CURRENT_TIMESTAMP not null,
    constraint uk_document_graph_vertex unique (kb_uuid, name, segment_uuid)
);
create index idx_dgv_segment on adi_document_graph_vertex (segment_uuid);
create index idx_dgv_doc on adi_document_graph_vertex (doc_uuid);
create index idx_dgv_element on adi_document_graph_vertex (kb_uuid, name);
comment on table adi_document_graph_vertex is 'Graph vertex <-> document segment provenance: one row per (vertex, segment) contribution. Authoritative for segment/doc-level graph cleanup and exclusivity judgement';
comment on column adi_document_graph_vertex.kb_uuid is 'Knowledge Base UUID (element addressing scope: vertices are identified by name within a KB)';
comment on column adi_document_graph_vertex.doc_uuid is 'Document UUID of the contributing segment (denormalized from adi_document_segment for doc-level queries)';
comment on column adi_document_graph_vertex.segment_uuid is 'Contributing segment uuid (adi_document_segment.uuid)';
comment on column adi_document_graph_vertex.name is 'Vertex entity name (same key GraphStoreIngestor uses to address vertices)';
comment on column adi_document_graph_vertex.entity_type is 'Entity type label from extraction (first-write wins, implicit endpoints empty string). Reserved for the future community-summary feature';
comment on column adi_document_graph_vertex.description is 'Entity description fragment extracted from THIS segment. Element-level description = concatenation of all contribution fragments (aggregated on read; never stored merged)';

create table adi_document_graph_edge
(
    id           bigserial primary key,
    kb_uuid      varchar(32)               not null,
    doc_uuid     varchar(32)               not null,
    segment_uuid varchar(32)               not null,
    source_name  varchar(256)              not null,
    target_name  varchar(256)              not null,
    description  text        default ''    not null,
    weight       double precision default 1.0,
    create_time  timestamp   default CURRENT_TIMESTAMP not null,
    constraint uk_document_graph_edge unique (kb_uuid, source_name, target_name, segment_uuid)
);
create index idx_dge_segment on adi_document_graph_edge (segment_uuid);
create index idx_dge_doc on adi_document_graph_edge (doc_uuid);
create index idx_dge_element on adi_document_graph_edge (kb_uuid, source_name, target_name);
comment on table adi_document_graph_edge is 'Graph edge <-> document segment provenance: one row per (edge, segment) contribution';
comment on column adi_document_graph_edge.kb_uuid is 'Knowledge Base UUID';
comment on column adi_document_graph_edge.doc_uuid is 'Document UUID of the contributing segment';
comment on column adi_document_graph_edge.segment_uuid is 'Contributing segment uuid (adi_document_segment.uuid)';
comment on column adi_document_graph_edge.source_name is 'Endpoint entity name A; canonically ordered with target_name by lexicographic order (smaller first) - NOT the extraction direction';
comment on column adi_document_graph_edge.target_name is 'Endpoint entity name B; canonically ordered with source_name by lexicographic order (larger second)';
comment on column adi_document_graph_edge.description is 'Relationship description fragment extracted from THIS segment; element-level description = concatenation of fragments';
comment on column adi_document_graph_edge.weight is 'Relationship strength given by THIS extraction; element-level weight = SUM over fragments';

create table adi_index_task
(
    id             bigserial primary key,
    kb_uuid        varchar(32)               not null,
    doc_uuid       varchar(32)               not null,
    user_id        bigint                    not null,
    segment_uuid   varchar(32) default ''    not null,
    target_type    varchar(20)               not null,
    task_type      varchar(20)               not null,
    index_version  int                       not null,
    status         varchar(20)               not null,
    fail_reason    varchar(500) default '' not null,
    user_msg       varchar(500) default '' not null,
    stop_flag      boolean     default false not null,
    executor_epoch varchar(32) default ''    not null,
    start_time     timestamp,
    heartbeat_time timestamp,
    create_time    timestamp   default CURRENT_TIMESTAMP not null,
    update_time    timestamp   default CURRENT_TIMESTAMP not null
);
-- Merge key includes index_version: one unfinished row per (target, type, version);
-- done rows leave the index and accumulate as history. A newer version therefore
-- always inserts fresh and can never be swallowed by a running row.
create unique index uk_index_task_active on adi_index_task (doc_uuid, segment_uuid, target_type, task_type, index_version) where status <> 'done';
create index idx_index_task_status on adi_index_task (status, id);
create index idx_index_task_doc on adi_index_task (doc_uuid);
comment on table adi_index_task is 'Index task queue: scheduling source of truth for all index writes (segmentation, embedding, graph extraction). At most one unfinished row per (doc_uuid, segment_uuid, target_type, task_type, index_version); done rows accumulate as run history; document-level tasks use empty segment_uuid';
comment on column adi_index_task.kb_uuid is 'Owning knowledge base uuid (denormalized for fan-out enqueue and audit; not part of the merge key)';
comment on column adi_index_task.doc_uuid is 'Target document uuid (never empty)';
comment on column adi_index_task.user_id is 'Triggering user; async executors have no ThreadContext, billing context is persisted here';
comment on column adi_index_task.segment_uuid is 'Target segment uuid for segment-level tasks; empty string for document-level tasks (PG unique indexes do not dedupe NULL)';
comment on column adi_index_task.target_type is 'document | segment';
comment on column adi_index_task.task_type is 'embedding | graphical';
comment on column adi_index_task.index_version is 'Snapshot of the target business table''s index_version at enqueue time: adi_document.index_version for document tasks, adi_document_segment.index_version for segment tasks. Part of the merge key: a newer version is always a fresh row; a running row can never swallow it';
comment on column adi_index_task.status is 'pending | running | done | failed. A newer-version enqueue supersedes same-key older pending rows to failed; failed is revived in place by a same-version re-enqueue (manual retry); done rows stay as run history';
comment on column adi_index_task.fail_reason is 'Truncated failure reason when status = failed (exception message, supersede notice, or the max-duration breaker notice); empty otherwise';
comment on column adi_index_task.user_msg is 'Locale-independent failure code with optional params (CODE|arg, e.g. INDEX_FAIL_MODEL_CALL|model-name or RAW|first-line-snippet), rendered per user locale at read time via the i18n bundles; empty = not converted yet, read side converts on the fly';
comment on column adi_index_task.stop_flag is 'Cooperative stop signal: set by a newer-version enqueue on this key''s older RUNNING row (status is NOT changed - the same-doc serialization gate stays closed until the executor aborts at its next checkpoint); reset to false on claim and on failed-row revive';
comment on column adi_index_task.executor_epoch is 'Execution epoch generated at claim: heartbeat / finalize / stop checks match on (id, epoch), so a zombie executor (its row was stale-reset and re-claimed under a new epoch) cannot finalize a row now owned by another executor';
comment on column adi_index_task.start_time is 'Claim time of the latest attempt (NULL while never run); update_time at done/failed is the finish time - the pair gives execution duration for history analysis';
comment on column adi_index_task.heartbeat_time is 'Executor liveness proof: initialized at claim and periodically refreshed while running (NULL when never run). A running row whose heartbeat is stale beyond the poller threshold is reset to pending (process-crash recovery)';
comment on column adi_index_task.update_time is 'Last row change (enqueue / supersede / claim / finish / recovery); plain audit column - liveness is judged by heartbeat_time, not this column';

-- ============================================================
-- System log: append-only log of system-level events and instance startups
-- ============================================================
create table adi_sys_log
(
    id           bigserial primary key,
    user_id      bigint        default 0                 not null,
    scene        varchar(64)   default ''  not null,
    before_value text          default ''                not null,
    after_value  text          default ''                not null,
    remark       text          default ''                not null,
    duration     int           default 0                 not null,
    create_time  timestamp     default CURRENT_TIMESTAMP not null,
    update_time  timestamp     default CURRENT_TIMESTAMP not null,
    is_deleted   boolean       default false             not null
);
comment on table adi_sys_log is 'Append-only log of system-level events (server startup and shutdown, credential re-encryption, sys_config edits)';
comment on column adi_sys_log.user_id is 'Operator; -1 = system-initiated, 0 = unspecified (column default)';
comment on column adi_sys_log.scene is 'Event scene key, e.g. server_startup, credential_reencrypt or sys_config:storage_location_ali_oss';
comment on column adi_sys_log.before_value is 'Stored value before the change (encrypted rows log ciphertext); empty string when not applicable, e.g. a bulk re-encryption logs counts in remark instead';
comment on column adi_sys_log.after_value is 'Stored value after the change (encrypted rows log ciphertext); empty string when not applicable';
comment on column adi_sys_log.remark is 'Free-text summary, e.g. the instance ip, port and uuid of a server_startup row or the per-surface counts of a credential re-encryption';
comment on column adi_sys_log.duration is 'Operation duration in ms';

create trigger trigger_sys_log_update_time
    before update
    on adi_sys_log
    for each row
execute procedure update_modified_column();
