declare namespace Workflow {
  import type { Node, Edge } from '@vue-flow/core'

  interface ComponentConfig {
    acl_request_scope?: 'all' | 'public' | 'private' | 'none'
    acl_allow_protocols?: string[]
    acl_allow_hosts?: string[]
    acl_allow_ports?: number[]
    acl_deny_hosts?: string[]
    acl_deny_ports?: number[]
    [key: string]: unknown
  }

  interface WorkflowComponent {
    id: string
    uuid: string
    name: string
    title: string
    remark: string
    displayOrder: number
    isEnable: boolean
    componentConfig?: ComponentConfig
  }

  interface WorkflowNode {
    id: string
    uuid: string
    workflowId: string
    workflowComponentId: string
    title: string
    remark: string
    inputConfig: { user_inputs: NodeIODefinition[], ref_inputs: NodeIORefDinition[] }
    nodeConfig: NodeConfig
    outputConfig: object
    positionX: number
    positionY: number

    workflowUuid: string
    wfComponent: WorkflowComponent
    sourceHandleIds: string[]
    targetHandleIds: string[]
  }

  interface WorkflowEdge {
    id: string
    uuid: string
    workflowId: string
    sourceNodeUuid: string
    sourceHandle: string
    targetNodeUuid: string

    workflowUuid: string
  }

  // 工作流信息
  interface WorkflowInfo {
    id: string
    uuid: string
    title: string
    remark: string
    isPublic: boolean
    nodes: WorkflowNode[]
    edges: WorkflowEdge[]
    userId: string
    userUuid: string
    userName: string
    createTime: string
    inaccessibleValuesCleared?: boolean
    // 复制接口返回：无权使用的内容被清空的节点，用于在画布上标出需要重新填写的位置
    warnings?: WorkflowNodeWarning[]

    deleteNodes: string[]
    deleteEdges: string[]
  }

  interface WorkflowUpdateReq {
    uuid: string
    nodes: WorkflowNode[]
    edges: WorkflowEdge[]
    deleteNodes: string[]
    deleteEdges: string[]
  }

  interface WorkflowNodeWarning {
    nodeUuid: string
    nodeTitle: string
    target: string
    reason: string
  }

  // 保存工作流的返回结果，warnings 是运行时会被访问控制拒绝的节点
  interface WorkflowUpdateResp extends WorkflowInfo {
    warnings?: WorkflowNodeWarning[]
  }

  // 工作流运行时信息
  interface WorkflowRuntime {
    id: string
    uuid: string
    workflowId: string
    input: any
    output: any
    status: number
    statusRemark: string
    createTime: string
    loading: boolean

    // Aggregated metrics across all nodes of this run (input/output tokens from LLM-typed nodes, total duration in ms)
    inputTokens?: number
    outputTokens?: number
    duration?: number

    wfUuid: string
    nodes: WfRuntimeNode[]
  }

  interface WfRuntimeNode {
    id: string
    uuid: string
    workflowRuntimeId: string
    nodeId: string
    //json object
    input: any
    //json object
    output: any
    status: number
    statusRemark: string
    createTime: string
    duration: number | null
    metadata: AnyNodeMetrics | null

    wfComponent: WorkflowComponent
    wfRuntimeUuid: string
    nodeUuid: string
    nodeTitle: string
    // 本次运行中该节点的失败原因，只在实时运行的推送里出现
    error?: string
  }

  // 节点标记的级别：error 是运行时失败，warning 是保存时发现的运行时会被拒绝的问题
  type WorkflowNodeErrorLevel = 'error' | 'warning'

  interface WorkflowNodeError {
    reason: string
    level: WorkflowNodeErrorLevel
  }

  // Runtime-level aggregated metrics snapshot (terminal): tokens from LLM-typed nodes, total duration
  interface RuntimeMetrics {
    inputTokens?: number
    outputTokens?: number
    duration?: number
  }

  // 节点执行可观测指标（基类） | Node execution observability metrics (base)
  interface NodeExecutionMetrics {
    type?: string
    durationMs?: number
  }

  // LLM 节点指标 | LLM node metrics
  interface LLMMetrics extends NodeExecutionMetrics {
    type: 'llm'
    inputTokens?: number
    outputTokens?: number
    modelName?: string
    modelPlatform?: string
  }

  // 图片生成节点指标 | Image generation node metrics
  interface ImageMetrics extends NodeExecutionMetrics {
    type: 'image'
    imageModelName?: string
    imageSize?: string
  }

  // HTTP 请求节点指标 | HTTP request node metrics
  interface HttpRequestMetrics extends NodeExecutionMetrics {
    type: 'http_request'
    httpStatusCode?: number
    httpMethod?: string
  }

  // 搜索节点指标 | Search node metrics
  interface SearchMetrics extends NodeExecutionMetrics {
    type: 'search'
    searchResultCount?: number
  }

  // 知识检索节点指标 | Knowledge retrieval node metrics
  interface KnowledgeRetrievalMetrics extends NodeExecutionMetrics {
    type: 'knowledge_retrieval'
    retrievalCount?: number
  }

  // 邮件发送节点指标 | Mail send node metrics
  interface MailMetrics extends NodeExecutionMetrics {
    type: 'mail'
    recipientCount?: number
    sendSuccess?: boolean
  }

  // 文档提取节点指标 | Document extractor node metrics
  interface DocumentMetrics extends NodeExecutionMetrics {
    type: 'document'
    fileCount?: number
    extractedCharCount?: number
  }

  // Agent 节点指标（在 LLMMetrics 字段之上扩展 RAG / Character 信息） | Agent node metrics
  interface AgentMetrics extends Omit<LLMMetrics, 'type'> {
    type: 'agent'
    retrievalCount?: number
    characterUuid?: string
  }

  type AnyNodeMetrics = LLMMetrics | AgentMetrics | ImageMetrics | HttpRequestMetrics
    | SearchMetrics | KnowledgeRetrievalMetrics | MailMetrics | DocumentMetrics

  interface WorkflowState {
    showCreateOrEditView: boolean
    createOrEditWfUuid: string
    selectedType: string
    activeWorkflowInfo: WorkflowInfo
    wfUuidToUIWorkflow: Map<string, UIWorkflow>
    activeUuid: string
    wfComponents: WorkflowComponent[]
    myWorkflows: WorkflowInfo[]
    publicWorkflows: WorkflowInfo[]
    loadingMyWorkflows: boolean,
    loadingPublicWorkflows: boolean,
    wfUuidToWfRuntimeLoading: Map<string, boolean>
    wfUuidToWfRuntimes: Map<string, WorkflowRuntime[]>
    // 有问题的节点：工作流 uuid -> 节点 uuid -> 原因与级别；下次运行或保存时清除
    wfUuidToNodeErrors: Map<string, Map<string, WorkflowNodeError>>
    operators: Operator[]
    submitting: boolean
  }

  interface InfoListResp {
    total: number,
    records: WorkflowInfo[]
  }

  interface WfRuntimesResp {
    total: number,
    records: WorkflowRuntime[]
  }

  interface NodeIODefinition {
    uuid: string
    type: number
    name: string
    title: string
    required: boolean

    //type === files
    limit: number
    //type === options
    multiple: boolean
  }

  //引用类型的输入输出定义
  interface NodeIORefDinition {
    uuid: string
    name: string
    node_param_name: string
    node_uuid: string
  }

  interface UserInput {
    uuid: string
    name: string
    content: UserInputContent

    required: boolean
  }

  interface UserInputContent {
    type: number
    value: any
    title: string
  }

  interface NodeIOData {
    title: string
    type: number
    value: any
  }

  interface NodeConfig {
  }

  interface NodeConfigStart implements NodeConfig {
  }

  interface NodeConfigAnswer implements NodeConfig {
    model_platform: string
    model_name: string
    prompt: string
  }

  //Classifier node
  interface NodeConfigClassifier implements NodeConfig {
    model_platform: string
    model_name: string
    categories: NodeConfigClassifierCategory[]
  }

  interface NodeConfigClassifierCategory {
    target_node_uuid: string
    category_uuid: string
    category_name: string
  }

  //Switcher node
  interface NodeConfigSwitcher implements NodeConfig {
    default_target_node_uuid: string
    cases: NodeConfigSwitcherCase[]
  }

  interface NodeConfigTemplate implements NodeConfig {
    template: string
  }

  interface NodeConfigEnd implements NodeConfig {
    result: string
  }

  interface NodeConfigKnowledgeRetrieval implements NodeConfig {
    knowledge_base_uuid: string
    knowledge_base_name: string
    score: number
    top_n: number
    is_strict: boolean
    default_response: string
  }

  interface NodeConfigSwitcherCase {
    uuid: string
    operator: string
    target_node_uuid: string
    conditions: NOdeConfigCaseCondition[]
  }

  interface NodeConfigSwitcherCaseCondition {
    uuid: string
    node_uuid: string
    node_param_name: string
    operator: string
    value: string
  }

  interface NodeConfigKeywordExtractor implements NodeConfig {
    model_platform: string
    model_name: string
    top_n: number
  }

  interface NodeConfigFaqExtractor implements NodeConfig {
    model_platform: string
    model_name: string
    top_n: number
  }

  interface NodeConfigGoogleSearch implements NodeConfig {
    query: string
    country: string
    language: string
    top_n: number
  }

  interface NodeConfigOpenAiImage implements NodeConfig {
    prompt: string
    size: string
    quality: string
  }

  interface NodeConfigImageGenerator implements NodeConfig {
    model_name: string
    prompt: string
    size: string
    seed: number
    quality?: string
  }

  interface NodeConfigHumanFeedback implements NodeConfig {
    tip: string
  }

  interface NodeConfigMailSend implements NodeConfig {
    sender_type: number
    cc_mails: string
    to_mails: string
    subject: string
    content: string
    smtp: {
      host: string
      port: number
    }
    sender: {
      name: string
      mail: string
      password: string
    }
  }

  interface NodeConfigHttpRequestParam {
    name: string
    value: string
  }

  interface NodeConfigHttpRequest implements NodeConfig {
    method: string
    url: string
    headers: NodeConfigHttpRequestParam[]
    params: NodeConfigHttpRequestParam[]
    text_body: string
    json_body: object
    form_data_body: NodeConfigHttpRequestParam[]
    form_urlencoded_body: NodeConfigHttpRequestParam[]
    content_type: string
    timeout: number
    retry_times: number
    clear_html: boolean
  }

  // Agent node
  interface NodeConfigAgent implements NodeConfig {
    character_uuid: string
    model_platform?: string
    model_name?: string
    prompt?: string
    enable_rag?: boolean
    enable_mcp?: boolean
    enable_web_search?: boolean
  }

  interface NodeIOData {
    name: string
    value: any
  }

  interface Operator {
    name: string
    desc: string
  }

  interface UIWorkflow {
    nodes: Node[]
    edges: Edge[]
  }

  interface InputLabel {
    label: string
    value: string
  }
}