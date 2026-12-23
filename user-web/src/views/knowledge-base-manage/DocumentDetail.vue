<script setup lang='ts'>
import type { DataTableColumns } from 'naive-ui'
import { NBreadcrumb, NBreadcrumbItem, NButton, NCard, NCollapse, NCollapseItem, NDataTable, NInput, NModal, NP, NSpace, NText, NUpload, NUploadDragger, useDialog, useLoadingBar, useMessage } from 'naive-ui'
import { computed, h, onActivated, onDeactivated, onMounted, onUnmounted, reactive, ref, watch } from 'vue'
import { useRoute, useRouter } from 'vue-router'
import ParentChildSegmentList from './components/ParentChildSegmentList.vue'
import QaSegmentList from './components/QaSegmentList.vue'
import FilePreviewModal from './components/FilePreviewModal.vue'
import QaImportFormatAlert from './components/QaImportFormatAlert.vue'
import ExpandableText from './components/ExpandableText.vue'
import { createStatusColumn, isSegmentRebuilding } from './components/segment-status'
import { useAuthStore } from '@/store'
import { knowledgeBaseEmptyInfo, knowledgeBaseEmptyItem } from '@/utils/functions'
import { t } from '@/locales'
import api from '@/api'

const route = useRoute()
const router = useRouter()
const ms = useMessage()
const dialog = useDialog()
const authStore = useAuthStore()

const { kbUuid } = route.params as { kbUuid: string; docUuid: string }
const curDocUuid = ref<string>('')

const curKb = reactive<KnowledgeBase.Info>(knowledgeBaseEmptyInfo())
const curDoc = reactive<KnowledgeBase.Document>(knowledgeBaseEmptyItem())
// Entry loads use the global top loading bar; poll refreshes are fully silent
const loadingBar = useLoadingBar()

const tableMaxHeight = ref<number>(400)

const segments = ref<KnowledgeBase.Segment[]>([])
const loading = ref(false)
// 模式由返回结构推断：questions 有值为 qa，children 有值为 parent_child
const segmentMode = ref<'text' | 'qa' | 'parent_child'>('text')
const paginationReactive = reactive({
  page: 1,
  pageSize: 20,
  itemCount: 0,
  prefix: () => t('common.total', { n: paginationReactive.itemCount }),
})

// Edit/add modal state: type picks the save API (qaPair = pair edit; question + isNew + no
// answerSegmentId = add QA pair). Both use dynamic question inputs — one input per question
const editState = reactive<{
  show: boolean
  type: 'segment' | 'question' | 'child' | 'qaPair'
  id?: string
  docUuid: string
  answerSegmentId?: string
  parentSegmentId?: string
  content: string
  questions: string[]
  answerContent?: string
  isNew: boolean
  // add-QA-pair retry progress: question texts already persisted this attempt
  savedQuestions?: string[]
}>({
  show: false,
  type: 'segment',
  docUuid: '',
  content: '',
  questions: [],
  isNew: false,
})
const submitting = ref(false)

const segmentModeLabel = computed(() => {
  if (segmentMode.value === 'qa')
    return t('knowledgeBase.segmentModeQa')
  if (segmentMode.value === 'parent_child')
    return t('knowledgeBase.segmentModeParentChild')
  return t('knowledgeBase.segmentModeText')
})

const embeddingStatusLabel = computed(() => {
  switch (curDoc.embeddingStatus) {
    case 'DOING':
      return t('knowledgeBase.statusProcessing')
    case 'DONE':
      return t('knowledgeBase.statusVectorized')
    case 'FAIL':
      return t('knowledgeBase.statusFailed')
    default:
      return t('knowledgeBase.statusNotVectorized')
  }
})

// Retry label mirrors what retryIndex actually retries (all failed dimensions, possibly both);
// QA mode with no pairs triggers AI generation instead
const retryDocLabel = computed(() => {
  if (segmentMode.value === 'qa' && paginationReactive.itemCount === 0)
    return t('knowledgeBase.aiGenerateQa')
  const embeddingFailed = curDoc.embeddingStatus === 'FAIL'
  const graphFailed = curDoc.graphicalStatus === 'FAIL'
  if (embeddingFailed && graphFailed)
    return t('knowledgeBase.retryBothIndex')
  if (graphFailed)
    return t('knowledgeBase.retryGraphitize')
  return t('knowledgeBase.retryVectorize')
})

// Failure list: the doc row keeps one fail_reason only; per-dimension reasons come from the task table
const indexFailures = ref<KnowledgeBase.IndexFailure[]>([])

const failureRows = computed(() => {
  const rows: { label: string; reason: string }[] = []
  const findByType = (type: string) => indexFailures.value.find(f => f.taskType === type)
  if (curDoc.embeddingStatus === 'FAIL')
    rows.push({ label: t('knowledgeBase.vectorize'), reason: findByType('embedding')?.userMsg || findByType('embedding')?.failReason || curDoc.failReason || t('knowledgeBase.statusFailed') })
  if (curDoc.graphicalStatus === 'FAIL')
    rows.push({ label: t('knowledgeBase.graphLabel'), reason: findByType('graphical')?.userMsg || findByType('graphical')?.failReason || curDoc.failReason || t('knowledgeBase.statusFailed') })
  return rows
})

const failureSummary = computed(() => {
  const dims: string[] = []
  if (curDoc.embeddingStatus === 'FAIL')
    dims.push(t('knowledgeBase.vectorize'))
  if (curDoc.graphicalStatus === 'FAIL')
    dims.push(t('knowledgeBase.graphLabel'))
  return t('knowledgeBase.indexFailedSummary', { dims: dims.join(', ') })
})

// Indexing in progress = executing (DOING) or queued (unfinished task rows): retry enqueues
// without setting DOING, so the doc stays FAIL while queued and taskUnfinished tells queued
// apart from finally failed
const taskUnfinished = ref(false)
const indexRunning = computed(() => curDoc.embeddingStatus === 'DOING' || curDoc.graphicalStatus === 'DOING')
// Retry submit lock: keep the "processing" state (button hidden) for at least 5s — it covers
// the request round-trip window before taskUnfinished is confirmed and rapid re-clicks on error
const retrySubmitting = ref(false)
const indexInProgress = computed(() => indexRunning.value || taskUnfinished.value || retrySubmitting.value)

const runningSummary = computed(() => {
  const dims: string[] = []
  if (curDoc.embeddingStatus === 'DOING' || (curDoc.embeddingStatus === 'FAIL' && (taskUnfinished.value || retrySubmitting.value)))
    dims.push(t('knowledgeBase.vectorize'))
  if (curDoc.graphicalStatus === 'DOING' || (curDoc.graphicalStatus === 'FAIL' && (taskUnfinished.value || retrySubmitting.value)))
    dims.push(t('knowledgeBase.graphLabel'))
  return t('knowledgeBase.indexRunningSummary', { dims: dims.join(', ') })
})

// While queued or executing, refresh every 3s (doc status + queue status) until it ends:
// done collapses the section, a final failure restores the retry button; a page reload
// mid-queue also recovers the processing state from the task status.
// Consecutive silent failures (doc deleted, expired token, network down) are capped so the
// poller cannot spin forever on a permanently failing request
const MAX_POLL_FAILURES = 5
let pollFailureCount = 0
let pollFailureReported = false
function resetPollFailures() {
  pollFailureCount = 0
  pollFailureReported = false
}
function recordPollFailure() {
  pollFailureCount++
  if (pollFailureCount >= MAX_POLL_FAILURES && !pollFailureReported) {
    pollFailureReported = true
    ms.error(t('knowledgeBase.pollStopped'))
  }
}
let docRefreshTimer: ReturnType<typeof setTimeout> | null = null
function scheduleDocRefresh() {
  if (docRefreshTimer)
    clearTimeout(docRefreshTimer)
  if (indexInProgress.value && pollFailureCount < MAX_POLL_FAILURES)
    docRefreshTimer = setTimeout(() => loadDocInfo(curDocUuid.value, true), 3000)
}

function editTitle() {
  if (editState.type === 'qaPair')
    return t('knowledgeBase.editQaPair')
  const prefix = editState.isNew
    ? (editState.type === 'question' ? t('knowledgeBase.addQaPair') : t('knowledgeBase.childChunks'))
    : t('common.edit')
  return prefix
}

// silent=true is a poll refresh: skip re-fetching KB info, swallow errors (next tick retries);
// entry-load progress is the caller's top loading bar, and post-retry refresh has no overlay
// QA generation (and index runs) finish asynchronously: on the DOING -> settled transition
// reload the segment list too — the list poller only runs while some segment row is rebuilding
// and an empty list (generation in progress) otherwise never picks up the finished pairs
async function loadDocInfo(docUuid: string, silent = false) {
  try {
    const docResp = await api.knowledgeBaseItemInfo<KnowledgeBase.Document>(docUuid)
    const wasDoing = curDoc.embeddingStatus === 'DOING'
    Object.assign(curDoc, docResp.data)
    if (wasDoing && curDoc.embeddingStatus !== 'DOING')
      loadList(paginationReactive.page, true)
    if (!silent) {
      const kbResp = await api.knowledgeBaseInfo<KnowledgeBase.Info>(kbUuid)
      Object.assign(curKb, kbResp.data)
    }
    indexFailures.value = []
    if (curDoc.embeddingStatus === 'FAIL' || curDoc.graphicalStatus === 'FAIL') {
      // Queued vs finally failed is decided by the queue status; a failed fetch degrades to
      // "finally failed" (retryable) without blocking the page
      try {
        const [failures, progress] = await Promise.all([
          api.documentIndexFailures<KnowledgeBase.IndexFailure[]>(docUuid),
          api.documentIndexProgress<boolean>(docUuid),
        ])
        indexFailures.value = failures.data || []
        taskUnfinished.value = !!progress.data
      } catch {
        indexFailures.value = []
        taskUnfinished.value = false
      }
    } else {
      taskUnfinished.value = false
    }
    // 列表为空时（如新建的 QA 文档）用文档自身的分段模式初始化，保证空态下也能新增
    if (segments.value.length === 0 && curDoc.segmentMode)
      segmentMode.value = curDoc.segmentMode as 'text' | 'qa' | 'parent_child'
    resetPollFailures()
  } catch (error: any) {
    if (!silent)
      ms.error(error.message ?? 'error')
    else
      recordPollFailure()
  } finally {
    scheduleDocRefresh()
  }
}

function retryRebuild(row: KnowledgeBase.Segment) {
  confirmToggleStatus(row, true)
}

// Repair vector drift: server clears missing embedding ids and enqueues re-embedding
function confirmRepairVector(row: KnowledgeBase.Segment) {
  dialog.warning({
    title: t('knowledgeBase.vectorMissing'),
    content: t('knowledgeBase.vectorMissingConfirm'),
    positiveText: t('common.confirm'),
    negativeText: t('common.cancel'),
    onPositiveClick: async () => {
      try {
        await api.documentSegmentRepairVector(row.uuid)
        ms.success(t('knowledgeBase.segmentSavedAndReindexing'))
        loadList(paginationReactive.page)
      } catch (error: any) {
        ms.error(error.message ?? 'error')
      }
    },
  })
}

// （重新）生成问答对：空=直接生成；已有数据=确认后替换式重新生成（服务端守卫在跑/生成中）
function confirmGenerateQa() {
  if (paginationReactive.itemCount > 0) {
    dialog.warning({
      title: t('knowledgeBase.regenerateQaTitle'),
      content: () => h('div', null, [
        h('div', t('knowledgeBase.regenerateQaConfirm')),
        h('div', { style: 'margin-top: 6px' }, t('knowledgeBase.generateQaModelLine', { model: curKb.ingestModelName || '-' })),
      ]),
      positiveText: t('common.confirm'),
      negativeText: t('common.cancel'),
      onPositiveClick: () => doGenerateQa(),
    })
    return
  }
  doGenerateQa()
}

async function doGenerateQa() {
  try {
    await api.knowledgeBaseItemAutoGenerateQa(curDocUuid.value)
    await loadDocInfo(curDocUuid.value)
    await loadList(1)
  } catch (error: any) {
    ms.error(error.message ?? 'error')
  }
}

// 导入问答对到当前文档（追加语义，相同答案并入既有段）：直传后端解析，成功后刷新
const showQaImportModal = ref(false)
const qaImportHeaders = { Authorization: '' }
// controlled file list: cleared after a successful import so reopening the modal starts fresh
// (a leftover finished row would block a new pick under :max=1)
const qaImportFileList = ref<import('naive-ui').UploadFileInfo[]>([])

async function onQaImportBefore(data: {
  file: import('naive-ui').UploadFileInfo
  fileList: import('naive-ui').UploadFileInfo[]
}) {
  // accept only filters the file picker, not drag-and-drop; guard the extension here
  if (!/\.(xlsx|xls|csv)$/i.test(data.file.name)) {
    ms.error(t('knowledgeBase.qaUploadFileHint'))
    return false
  }
  return true
}

// non-2xx responses fire @error, not @finish: without this handler the row just hangs silently
function onQaImportError({ event }: { event?: ProgressEvent }) {
  const xhr = event?.target as XMLHttpRequest | undefined
  let message = ''
  try {
    message = JSON.parse(xhr?.response || '{}').message || ''
  } catch {
    message = ''
  }
  ms.error(message || t('common.uploadFailed'))
}

watch(() => authStore.token, (val) => {
  if (val)
    qaImportHeaders.Authorization = val
}, { immediate: true })

async function downloadQaTemplate() {
  try {
    const resp = await api.downloadQaImportTemplate()
    const url = URL.createObjectURL(resp.data)
    const link = document.createElement('a')
    link.href = url
    link.download = 'qa_import_template.csv'
    link.click()
    // revoke after the download has started: immediate revocation can abort it in some browsers
    setTimeout(() => URL.revokeObjectURL(url), 0)
  } catch (error: any) {
    ms.error(error.message ?? 'error')
  }
}

function onQaImportFinish({ event }: { event?: ProgressEvent }) {
  showQaImportModal.value = false
  try {
    const resp = JSON.parse((event?.target as XMLHttpRequest)?.responseText || '{}')
    if (resp.success) {
      ms.success(t('common.uploadSuccess'))
      qaImportFileList.value = []
      loadDocInfo(curDocUuid.value)
      loadList(1)
    } else {
      ms.error(resp.message || 'error')
    }
  } catch (error: any) {
    ms.error(error.message ?? 'error')
  }
}

// Document-level retry: gated on the status columns; guarded against re-trigger while running
async function retryDocIndex() {
  if (indexInProgress.value)
    return
  retrySubmitting.value = true
  // Hold for at least 5s: covers the round-trip before taskUnfinished is confirmed and rapid
  // re-clicks on error; indexInProgress takes over seamlessly when the lock expires
  setTimeout(() => {
    retrySubmitting.value = false
  }, 5000)
  try {
    await api.knowledgeBaseItemRetryIndex(curDocUuid.value)
    await loadDocInfo(curDocUuid.value)
    await loadList(paginationReactive.page)
  } catch (error: any) {
    ms.error(error.message ?? 'error')
  }
}

// One-click graph extraction for this doc (same endpoint as the batch index modal,
// graphical only); enqueue marks the dimension DOING so the poll takes over
async function graphitize() {
  if (indexInProgress.value)
    return
  try {
    await api.knowledgeBaseItemsIndexing([curDocUuid.value], ['graphical'])
    ms.success(t('knowledgeBase.indexTaskRunning'))
    await loadDocInfo(curDocUuid.value)
  } catch (error: any) {
    ms.error(error.message ?? 'error')
  }
}

// Graph extraction runs the KB ingest model and consumes its tokens; confirm before enqueuing
function confirmGraphitize() {
  if (indexInProgress.value)
    return
  const d = dialog.warning({
    title: t('knowledgeBase.clickToGraph'),
    content: t('knowledgeBase.graphitizeConfirm', { model: curKb.ingestModelName || '-' }),
    positiveText: t('common.confirm'),
    negativeText: t('common.cancel'),
    onPositiveClick: async () => {
      // 同 confirmRebuild：置 loading 防连点重复提交
      d.loading = true
      try {
        await graphitize()
      } finally {
        d.loading = false
      }
    },
  })
}

// 文档级重建：embedding=按现有分段重嵌（问答文档重嵌问题）；graphical=重抽图谱
// Doc-level rebuild: embedding re-embeds existing segments (QA docs re-embed questions); graphical re-extracts
function confirmRebuild(indexType: 'embedding' | 'graphical') {
  if (indexInProgress.value)
    return
  const d = dialog.warning({
    title: t(indexType === 'embedding' ? 'knowledgeBase.rebuildEmbedding' : 'knowledgeBase.rebuildGraphical'),
    content: indexType === 'embedding'
      ? t('knowledgeBase.rebuildEmbeddingDocConfirm', { title: curDoc.title })
      : () => h('span', null, [
          t('knowledgeBase.rebuildGraphicalDocConfirmPrefix', { title: curDoc.title, model: curKb.ingestModelName || '-' }),
          h('strong', null, t('knowledgeBase.rebuildGraphicalDocConfirmToken')),
          t('knowledgeBase.rebuildGraphicalDocConfirmSuffix'),
        ]),
    positiveText: t('common.confirm'),
    negativeText: t('common.cancel'),
    onPositiveClick: async () => {
      // 返回 Promise 时 naive-ui 会等请求结束才关弹窗，期间按钮可被连点：置 loading 防重复提交
      d.loading = true
      try {
        await api.documentRebuild(curDocUuid.value, indexType)
        ms.success(t('knowledgeBase.indexTaskRunning'))
        await loadDocInfo(curDocUuid.value)
      } catch (error: any) {
        ms.error(error.message ?? 'error')
      } finally {
        d.loading = false
      }
    },
  })
}

// 正文弹窗：只读查看；编辑跳转文档编辑页——正文编辑联动标题/摘要/模式切换/自动生成
// 等一系列文档级语义，统一在编辑页完成，不在详情页复刻 saveOrUpdate 的子集
const showRawContent = ref(false)

function goEditDocument() {
  showRawContent.value = false
  router.push(`/kb-manage/${kbUuid}/document/${curDocUuid.value}`)
}

function goGraph() {
  router.push({ name: 'DocumentGraph', params: { kbUuid, docUuid: curDocUuid.value } })
}

// Attachment preview mirrors the list page's attachment column
const filePreview = reactive({
  show: false,
  url: '',
  name: '',
})

async function openAttachment() {
  try {
    const resp = await api.documentAttachment<{ name: string; url: string }>(curDocUuid.value)
    if (resp.data?.url) {
      filePreview.url = resp.data.url
      filePreview.name = resp.data.name || curDoc.title
      filePreview.show = true
    }
  } catch (error: any) {
    ms.error(error.message ?? 'error')
  }
}

// silent=true is a rebuild poll: no table loading flash; user actions (paging) use non-silent
async function loadList(currentPage: number, silent = false) {
  if (!silent)
    loading.value = true
  try {
    const resp = await api.documentSegmentList<PageResponse>(curDocUuid.value, currentPage, paginationReactive.pageSize)
    segments.value = resp.data.records
    if (segments.value.length > 0) {
      if (segments.value[0].questions)
        segmentMode.value = 'qa'
      else if (segments.value[0].children)
        segmentMode.value = 'parent_child'
      else
        segmentMode.value = 'text'
    }
    paginationReactive.page = currentPage
    paginationReactive.itemCount = resp.data.total
    // 删除末页最后一条后回退到第一页，避免停留在空页
    if (segments.value.length === 0 && currentPage > 1) {
      await loadList(1, silent)
      return
    }
  } catch (error: any) {
    if (!silent)
      ms.error(error.message ?? 'error')
    else
      recordPollFailure()
  } finally {
    loading.value = false
    scheduleAutoRefresh()
  }
}

// 存在重建中的段时定时刷新列表，直至全部完成
let refreshTimer: ReturnType<typeof setTimeout> | null = null
function scheduleAutoRefresh() {
  if (refreshTimer)
    clearTimeout(refreshTimer)
  if (segments.value.some(s => isSegmentRebuilding(s)) && pollFailureCount < MAX_POLL_FAILURES)
    refreshTimer = setTimeout(() => loadList(paginationReactive.page, true), 3000)
}

function openEdit(type: 'segment' | 'child', row: any) {
  Object.assign(editState, {
    show: true,
    type,
    id: row.id,
    docUuid: curDocUuid.value,
    answerSegmentId: row.answerSegmentId,
    parentSegmentId: row.parentSegmentId,
    content: row.content,
    isNew: false,
  })
}

function openAddQaPair() {
  Object.assign(editState, {
    show: true,
    type: 'question',
    id: undefined,
    docUuid: curDocUuid.value,
    answerSegmentId: undefined,
    answerContent: '',
    content: '',
    questions: [''],
    isNew: true,
    savedQuestions: [],
  })
}

function openAddChild(parentSegmentId: string) {
  Object.assign(editState, {
    show: true,
    type: 'child',
    id: undefined,
    docUuid: curDocUuid.value,
    parentSegmentId,
    content: '',
    isNew: true,
  })
}

// Pair edit: one input per question (prefilled), answer in its own box; saved via content diff
function openEditQaPair(row: KnowledgeBase.Segment) {
  Object.assign(editState, {
    show: true,
    type: 'qaPair',
    id: row.id,
    docUuid: curDocUuid.value,
    answerSegmentId: row.id,
    content: '',
    questions: (row.questions || []).map(q => q.content),
    answerContent: row.content,
    isNew: false,
  })
}

async function saveEdit() {
  // Question-set types (pair edit / add QA pair): one input per question; trim, drop blanks, dedupe
  const questionListType = editState.type === 'qaPair' || (editState.type === 'question' && editState.isNew)
  const questions = [...new Set(editState.questions.map(q => q.trim()).filter(q => q.length > 0))]
  if (questionListType) {
    if (questions.length === 0 || !(editState.answerContent || '').trim()) {
      ms.warning(t('common.inputPlaceholder'))
      return
    }
  } else if (!editState.content.trim()) {
    ms.warning(t('common.inputPlaceholder'))
    return
  }
  try {
    submitting.value = true
    if (editState.type === 'segment') {
      await api.documentSegmentSaveOrUpdate({ id: editState.id!, docUuid: editState.docUuid, content: editState.content } as KnowledgeBase.Segment)
    } else if (editState.type === 'qaPair') {
      // Server diffs by content: unchanged questions keep vectors, answer-only changes do not
      // re-embed — hence the generic save-success message
      await api.documentQaPairSaveOrUpdate({
        docUuid: editState.docUuid,
        answerSegmentId: editState.answerSegmentId,
        answerContent: editState.answerContent,
        questions,
      })
      ms.success(t('common.saveSuccess'))
      editState.show = false
      loadList(paginationReactive.page)
      return
    } else if (editState.type === 'question') {
      // Add QA pair: the first unsaved question creates the answer segment (unless a previous
      // attempt already created it); the rest attach to it. Persisted texts are tracked so a
      // mid-loop failure retries the missing ones instead of duplicating the answer segment and
      // already-saved questions (the backend also rejects duplicate question texts); text keys
      // survive list edits between attempts, an index counter would not
      const saved = new Set(editState.savedQuestions ?? [])
      for (const question of questions) {
        if (saved.has(question))
          continue
        const resp = await api.documentSegmentQuestionSaveOrUpdate<any>({
          docUuid: editState.docUuid,
          answerContent: editState.answerSegmentId ? undefined : editState.answerContent,
          answerSegmentId: editState.answerSegmentId,
          content: question,
        })
        if (!editState.answerSegmentId)
          editState.answerSegmentId = resp.data?.answerSegmentId
        saved.add(question)
        editState.savedQuestions = [...saved]
      }
    } else {
      await api.documentSegmentChildSaveOrUpdate({
        id: editState.id,
        docUuid: editState.docUuid,
        parentSegmentId: editState.parentSegmentId,
        content: editState.content,
      })
    }
    ms.success(t('knowledgeBase.segmentSavedAndReindexing'))
    editState.show = false
    loadList(paginationReactive.page)
  } catch (error: any) {
    ms.error(error.message ?? 'error')
  } finally {
    submitting.value = false
  }
}

function confirmDelete(type: 'segment' | 'child', uuid: string) {
  // Parent segment deletion cascades to its child chunks and their vectors
  const parent = type === 'segment' && segmentMode.value === 'parent_child'
  dialog.warning({
    title: parent ? t('knowledgeBase.deleteParent') : t('common.delete'),
    content: parent ? t('knowledgeBase.deleteParentConfirm') : t('common.deleteConfirmTip'),
    positiveText: t('common.confirm'),
    negativeText: t('common.cancel'),
    onPositiveClick: async () => {
      try {
        if (type === 'segment')
          await api.documentSegmentDel(uuid)
        else
          await api.documentSegmentChildDel(uuid)
        ms.success(t('common.deleteSuccess'))
        loadList(paginationReactive.page)
      } catch (error: any) {
        ms.error(error.message ?? 'error')
      }
    },
  })
}

// 停用分段会删除其向量与图谱数据（同步清理，耗时随图谱足迹增长）；启用会重新生成（图谱抽取消耗模型额度），操作前均需确认。
// 文档未图谱化时后端只处理向量，提示词同步收敛为仅向量口径
function confirmToggleStatus(row: KnowledgeBase.Segment, isEnabled: boolean) {
  const hasGraph = curDoc.graphicalStatus === 'DONE'
  const content = isEnabled
    ? (hasGraph ? t('knowledgeBase.segmentEnableConfirm') : t('knowledgeBase.segmentEnableVectorOnlyConfirm'))
    : (hasGraph ? t('knowledgeBase.segmentDisableConfirm') : t('knowledgeBase.segmentDisableVectorOnlyConfirm'))
  dialog.warning({
    title: isEnabled ? t('knowledgeBase.enable') : t('knowledgeBase.disable'),
    content,
    positiveText: t('common.confirm'),
    negativeText: t('common.cancel'),
    onPositiveClick: async () => {
      // The toggle request runs the index cleanup/rebuild setup synchronously; keep a visible
      // global indicator next to the dialog button spinner until it settles
      loadingBar.start()
      try {
        await api.documentSegmentToggleStatus({ uuid: row.uuid, isEnabled })
        ms.success(t('common.saveSuccess'))
        await loadList(paginationReactive.page)
        loadingBar.finish()
      } catch (error: any) {
        loadingBar.error()
        ms.error(error.message ?? 'error')
      }
    },
  })
}

// Rechunk replaces every child chunk under the parent with a fresh split of the parent content
function confirmRegenerateChildren(row: KnowledgeBase.Segment) {
  dialog.warning({
    title: t('knowledgeBase.rechunkChildren'),
    content: t('knowledgeBase.rechunkChildrenConfirm'),
    positiveText: t('common.confirm'),
    negativeText: t('common.cancel'),
    onPositiveClick: async () => {
      try {
        await api.documentSegmentChildRegenerate({ id: row.id, docUuid: curDocUuid.value })
        ms.success(t('knowledgeBase.segmentSavedAndReindexing'))
        loadList(paginationReactive.page)
      } catch (error: any) {
        ms.error(error.message ?? 'error')
      }
    },
  })
}

// Text mode table columns; qa and parent_child modes render their own list components
const createColumns = (): DataTableColumns<KnowledgeBase.Segment> => [
  {
    title: '#',
    key: 'position',
    width: 60,
    render: row => row.position + 1,
  },
  {
    title: t('knowledgeBase.docFragment'),
    key: 'content',
    render: row => h(ExpandableText, { text: row.content, lines: 3 }),
  },
  {
    title: t('knowledgeBase.segmentHitCount'),
    key: 'hitCount',
    width: 90,
  },
  {
    title: t('knowledgeBase.wordCount'),
    key: 'wordCount',
    width: 90,
  },
  createStatusColumn(t, { onRetry: retryRebuild, onRepair: confirmRepairVector }),
  {
    title: t('common.action'),
    key: 'actions',
    width: 140,
    render: row => h('div', { class: 'flex items-center gap-2' }, {
      default: () => [
        h(NButton, { text: true, type: 'primary', size: 'small', onClick: () => openEdit('segment', row) }, { default: () => t('common.edit') }),
        h(NButton, { text: true, type: 'primary', size: 'small', onClick: () => confirmToggleStatus(row, row.isEnabled === false) }, { default: () => row.isEnabled === false ? t('knowledgeBase.enable') : t('knowledgeBase.disable') }),
        h(NButton, { text: true, type: 'error', size: 'small', onClick: () => confirmDelete('segment', row.uuid) }, { default: () => t('common.delete') }),
      ],
    }),
  },
]

const columns = computed<DataTableColumns<KnowledgeBase.Segment>>(() => createColumns())

async function onHandlePageChange(currentPage: number) {
  loadList(currentPage)
}

watch(
  () => route.params.docUuid,
  (docUuid) => {
    const uuid = Array.isArray(docUuid) ? docUuid[0] : docUuid
    if (uuid) {
      curDocUuid.value = uuid
      // Entry loads share the global top loading bar; no local spinners
      loadingBar.start()
      Promise.all([loadDocInfo(uuid), loadList(1)]).finally(() => loadingBar.finish())
    }
  },
  { immediate: true },
)

onMounted(() => {
  tableMaxHeight.value = window.innerHeight - 420
})

onUnmounted(() => {
  if (refreshTimer)
    clearTimeout(refreshTimer)
  if (docRefreshTimer)
    clearTimeout(docRefreshTimer)
})

// KeepAlive caches this page per route: mid-indexing navigation away must pause the pollers
// (the deactivated instance keeps running otherwise) and coming back must resume them;
// re-activation also clears the failure cap so a recovered network can resume polling
onDeactivated(() => {
  if (refreshTimer)
    clearTimeout(refreshTimer)
  if (docRefreshTimer)
    clearTimeout(docRefreshTimer)
})
onActivated(() => {
  resetPollFailures()
  scheduleDocRefresh()
  scheduleAutoRefresh()
})
</script>

<template>
  <div class="p-4">
    <NBreadcrumb separator=">">
      <NBreadcrumbItem href="/">
        {{ t('common.home') }}
      </NBreadcrumbItem>
      <NBreadcrumbItem href="/#/kb-manage">
        {{ t('knowledgeBase.myKnowledgeBase') }}
      </NBreadcrumbItem>
      <NBreadcrumbItem :href="`/#/kb-manage/${kbUuid}`">
        {{ curKb.title }}
      </NBreadcrumbItem>
      <NBreadcrumbItem :clickable="false">
        {{ curDoc.title }}
      </NBreadcrumbItem>
    </NBreadcrumb>
    <NCard style="margin-top: 12px" :title="curDoc.title" hoverable>
      <div style="white-space: pre-wrap;">
        {{ curDoc.brief }}
      </div>
      <div class="flex flex-wrap gap-x-6 gap-y-1 mt-2" style="font-size: 12px; opacity: 0.7;">
        <span>{{ t('knowledgeBase.segmentMode') }}: {{ segmentModeLabel }}</span>
        <span>{{ t('knowledgeBase.vectorize') }}: {{ embeddingStatusLabel }}</span>
        <span>{{ t('knowledgeBase.wordCount') }}: {{ curDoc.wordCount }}</span>
        <span>{{ t('knowledgeBase.embeddingHitCount') }}: {{ curDoc.embeddingHitCount }}</span>
        <span>{{ t('knowledgeBase.createTime') }}: {{ curDoc.createTime }}</span>
        <span>{{ t('knowledgeBase.updateTime') }}: {{ curDoc.updateTime }}</span>
      </div>
      <!-- content → metadata → actions -->
      <div class="flex items-center gap-4 mt-3">
        <!-- remark is the document's own content regardless of segment mode -->
        <NButton text type="primary" size="tiny" @click="showRawContent = true">
          {{ t('knowledgeBase.viewRawContent') }}
        </NButton>
        <!-- Only file-converted documents carry a source file -->
        <NButton v-if="curDoc.sourceFileId" text type="primary" size="tiny" @click="openAttachment">
          {{ t('knowledgeBase.viewAttachment') }}
        </NButton>
        <!-- Not graphitized yet: hint text with a one-click generate action (confirm dialog
             first, since extraction runs the KB ingest model and consumes tokens) -->
        <span v-if="curDoc.graphicalStatus === 'NONE'" style="font-size: 12px;">
          {{ t('knowledgeBase.graphNotGenerated') }}
          <NButton text type="primary" size="tiny" :disabled="indexInProgress" @click="confirmGraphitize">
            {{ t('knowledgeBase.clickToGraph') }}
          </NButton>
        </span>
        <NButton v-else text type="primary" size="tiny" @click="goGraph">
          {{ t('knowledgeBase.openGraph') }}
        </NButton>
        <NButton text type="warning" size="tiny" @click="goEditDocument">
          {{ t('common.edit') }}
        </NButton>
        <NButton text type="warning" size="tiny" :disabled="indexInProgress" @click="confirmRebuild('embedding')">
          {{ t('knowledgeBase.rebuildEmbedding') }}
        </NButton>
        <NButton text type="warning" size="tiny" :disabled="indexInProgress" @click="confirmRebuild('graphical')">
          {{ t('knowledgeBase.rebuildGraphical') }}
        </NButton>
      </div>
    </NCard>
    <NCard style="margin-top: 12px" :title="segmentMode === 'qa' ? t('knowledgeBase.qaPairList') : t('knowledgeBase.segmentList')" hoverable>
      <template #header-extra>
        <NSpace v-if="segmentMode === 'qa' && curDoc.embeddingStatus !== 'DOING'" :wrap="false" :size="8">
          <NButton size="small" type="primary" @click="openAddQaPair">
            {{ t('knowledgeBase.addQaPair') }}
          </NButton>
          <NButton size="small" ghost @click="showQaImportModal = true">
            {{ t('knowledgeBase.importQa') }}
          </NButton>
          <NButton size="small" ghost @click="confirmGenerateQa">
            {{ paginationReactive.itemCount > 0 ? t('knowledgeBase.regenerateQa') : t('knowledgeBase.aiGenerateQa') }}
          </NButton>
        </NSpace>
      </template>
      <ParentChildSegmentList
        v-if="segmentMode === 'parent_child'"
        :segments="segments" :page="paginationReactive.page" :page-size="paginationReactive.pageSize"
        :item-count="paginationReactive.itemCount" :loading="loading"
        @edit-segment="seg => openEdit('segment', seg)"
        @edit-child="child => openEdit('child', child)"
        @add-child="openAddChild"
        @delete-child="uuid => confirmDelete('child', uuid)"
        @delete-segment="uuid => confirmDelete('segment', uuid)"
        @toggle-status="seg => confirmToggleStatus(seg, seg.isEnabled === false)"
        @rechunk="confirmRegenerateChildren"
        @retry="retryRebuild"
        @repair="confirmRepairVector"
        @update:page="onHandlePageChange"
      />
      <QaSegmentList
        v-else-if="segmentMode === 'qa'"
        :segments="segments" :page="paginationReactive.page" :page-size="paginationReactive.pageSize"
        :item-count="paginationReactive.itemCount" :loading="loading" :max-height="tableMaxHeight"
        @edit-pair="openEditQaPair"
        @delete-segment="uuid => confirmDelete('segment', uuid)"
        @toggle-status="seg => confirmToggleStatus(seg, seg.isEnabled === false)"
        @retry="retryRebuild"
        @repair="confirmRepairVector"
        @update:page="onHandlePageChange"
      />
      <NDataTable
        v-else
        remote :loading="loading" :max-height="tableMaxHeight" :columns="columns" :data="segments"
        :row-key="(row: KnowledgeBase.Segment) => row.uuid"
        :pagination="paginationReactive" :single-line="false" :bordered="true" @update:page="onHandlePageChange"
      />
    </NCard>

    <!-- Failure list: collapsed by default, the header keeps failures visible; expanding shows
         per-dimension reasons. While retrying it switches to the running state (button hidden)
         and auto-refreshes via polling -->
    <NCollapse v-if="failureRows.length > 0 || indexInProgress" style="margin-top: 12px">
      <NCollapseItem name="indexFailures">
        <template #header>
          <div class="flex items-center justify-between w-full pr-2">
            <span :style="{ color: indexInProgress ? '#f0a020' : '#d03050', fontWeight: '600' }">
              {{ indexInProgress ? runningSummary : failureSummary }}
            </span>
            <NButton v-if="!indexInProgress" size="small" type="error" @click.stop="retryDocIndex">
              {{ retryDocLabel }}
            </NButton>
          </div>
        </template>
        <ul v-if="failureRows.length > 0" class="flex flex-col gap-1 m-0 p-0" style="list-style: none;">
          <li v-for="row in failureRows" :key="row.label">
            <span style="font-weight: 600;">{{ row.label }}:</span> {{ row.reason }}
          </li>
        </ul>
      </NCollapseItem>
    </NCollapse>

    <NModal v-model:show="editState.show" style="width: 60%;" preset="card" :title="editTitle()">
      <NSpace vertical>
        <!-- Question set (add QA pair / pair edit): one input per question; the API layer
             collapses any newlines so users never need to care -->
        <template v-if="editState.type === 'qaPair' || (editState.type === 'question' && editState.isNew)">
          <div>{{ t('knowledgeBase.qaQuestion') }}</div>
          <div v-for="(_, idx) in editState.questions" :key="idx" class="flex items-center gap-2">
            <NInput v-model:value="editState.questions[idx]" :placeholder="t('knowledgeBase.qaQuestionInputPlaceholder')" />
            <NButton
              v-if="editState.questions.length > 1" text type="error" size="tiny"
              @click="editState.questions.splice(idx, 1)"
            >
              ✕
            </NButton>
          </div>
          <NButton dashed size="small" @click="editState.questions.push('')">
            + {{ t('knowledgeBase.addQuestion') }}
          </NButton>
          <span style="font-size: 12px; opacity: 0.65;">{{ t('knowledgeBase.qaQuestionMultiTip') }}</span>
        </template>
        <!-- text segment / qa answer / parent chunk: multiline content -->
        <template v-else>
          <NInput
            v-model:value="editState.content"
            type="textarea"
            :autosize="{ minRows: 6, maxRows: 16 }"
          />
        </template>
        <!-- Answer input for add-pair / pair-edit; questions first, matching column order -->
        <template v-if="editState.type === 'qaPair' || (editState.type === 'question' && editState.isNew)">
          {{ t('knowledgeBase.qaAnswer') }}
          <NInput
            v-model:value="editState.answerContent"
            type="textarea"
            :autosize="{ minRows: 3, maxRows: 8 }"
          />
        </template>
        <div class="flex justify-end gap-2">
          <NButton @click="editState.show = false">
            {{ t('common.cancel') }}
          </NButton>
          <NButton type="primary" :loading="submitting" @click="saveEdit">
            {{ t('common.confirm') }}
          </NButton>
        </div>
      </NSpace>
    </NModal>

    <NModal v-model:show="showRawContent" style="width: 70%" preset="card" :title="curDoc.title">
      <div style="white-space: pre-wrap; max-height: 65vh; overflow: auto; font-size: 13px;">
        {{ curDoc.remark }}
      </div>
      <template #footer>
        <div class="flex justify-end gap-2">
          <NButton size="small" @click="showRawContent = false">
            {{ t('common.cancel') }}
          </NButton>
          <NButton size="small" type="primary" @click="goEditDocument">
            {{ t('common.edit') }}
          </NButton>
        </div>
      </template>
    </NModal>

    <NModal v-model:show="showQaImportModal" style="width: 60%;" preset="card" :title="t('knowledgeBase.importQaTo', { name: curDoc.title })">
      <NSpace vertical>
        <QaImportFormatAlert />
        <NUpload
          v-model:file-list="qaImportFileList"
          :max="1" accept=".xlsx,.xls,.csv" directory-dnd
          :action="`/api/document/importQa/${curDocUuid}`"
          :headers="qaImportHeaders" @before-upload="onQaImportBefore" @finish="onQaImportFinish"
          @error="onQaImportError"
        >
          <NUploadDragger>
            <NText style="font-size: 16px">
              {{ t('knowledgeBase.clickOrDragToUpload') }}
            </NText>
            <NP depth="3" style="margin: 8px 0 0 0">
              XLSX / CSV
            </NP>
          </NUploadDragger>
        </NUpload>
        <NSpace>
          <NButton type="primary" ghost @click="downloadQaTemplate">
            {{ t('knowledgeBase.downloadTemplate') }}
          </NButton>
        </NSpace>
      </NSpace>
    </NModal>
    <FilePreviewModal v-model:show="filePreview.show" :file-url="filePreview.url" :file-name="filePreview.name" />
  </div>
</template>
