<script lang="ts" setup>
import { computed, onMounted, ref, watch } from 'vue'
import { NInput } from 'naive-ui'
import { AgentNodeProperty, AnswerNodeProperty, ClassifierNodeProperty, DocumentExtractorNodeProperty, EndNodeProperty, FaqExtractorNodeProperty, GoogleNodeProperty, HttpRequestNodeProperty, HumanFeedbackNodeProperty, ImageGeneratorNodeProperty, KeywordExtractorNodeProperty, KnowledgeRetrievalNodeProperty, MailSendNodeProperty, OpenAiImageNodeProperty, StartNodeProperty, SwticherNodeProperty, TemplateNodeProperty } from './components/nodes'
import { useWfStore } from '@/store'
import { t } from '@/locales'
import { SvgIcon } from '@/components/common'
import { getIconByComponentName, getIconClassByComponentName } from '@/utils/workflow-util'
import { emptyWorkflowNode } from '@/utils/functions'

interface Props {
  workflow: Workflow.WorkflowInfo
  uiWorkflow: Workflow.UIWorkflow
  hidePropertyPanel: boolean
  wfNode?: Workflow.WorkflowNode
}

const props = withDefaults(defineProps<Props>(), {
  hidePropertyPanel: false,
  wfNode: () => emptyWorkflowNode(),
})

const wfStore = useWfStore()
const nodeTitle = ref<string>(props.wfNode.title)
const nodeIssue = computed(() => wfStore.getNodeError(props.workflow.uuid, props.wfNode.uuid))
const issueClass = computed(() => wfStore.getNodeErrorLevel(props.workflow.uuid, props.wfNode.uuid) === 'warning'
  ? 'bg-yellow-50 text-yellow-700'
  : 'bg-red-50 text-red-600')

watch(
  () => props.wfNode,
  (newVal) => {
    if (newVal)
      nodeTitle.value = newVal.title
  },
  { immediate: true, deep: true },
)
watch(
  () => nodeTitle,
  (newVal) => {
    if (newVal)
      wfStore.updateWfNodeTitle(props.workflow.uuid, props.wfNode.uuid, newVal.value)
  },
  { immediate: true, deep: true },
)
onMounted(() => {
  console.log('props.wfNode.title', props.wfNode.title)
  nodeTitle.value = props.wfNode.title
})
</script>

<template>
  <div v-if="!hidePropertyPanel && wfNode" class="absolute right-0 top-20 bottom-3 flex flex-col bg-white rounded-lg shadow-xl">
    <!-- 右侧属性面板 -->
    <div class="px-3 pt-5 h-full flex flex-col min-h-0" style="width:600px">
      <div class="w-full flex flex-col border-b divide-gray-400 pb-3 mb-5 shrink-0">
        <div class="text-3xl flex items-center h-10 mb-2">
          <SvgIcon
            class="mt-1 mr-2" :class="getIconClassByComponentName(wfNode.wfComponent.name)"
            :icon="getIconByComponentName(wfNode.wfComponent.name)"
          />
          <NInput
            v-model:value="nodeTitle" :placeholder="t('workflow.nodeNamePlaceholder')" class="h-8 border-gray-100"
            style="font-size: 1rem;line-height: 1.5rem;font-weight: 700;"
          />
        </div>
        <!-- <div class="mb-2">
                    <NInput v-model:value="selectedNode.data.remark" placeholder="该节点功能描述" />
                  </div> -->
        <div class="text-sm text-gray-500">
          {{ t('workflow.componentFunction') }}{{ wfNode.wfComponent.remark }}
        </div>
        <div v-if="nodeIssue" class="mt-3 flex items-start rounded-md px-3 py-2 text-sm" :class="issueClass">
          <SvgIcon class="shrink-0 mr-2 mt-0.5" icon="ri:error-warning-fill" />
          <span class="break-all">{{ nodeIssue }}</span>
        </div>
      </div>
      <div class="overflow-y-auto flex-1 min-h-0">
        <StartNodeProperty
          v-if="wfNode.wfComponent.name === 'Start'" :key="wfNode.uuid" :workflow="workflow"
          :wf-node="wfNode"
        />
        <AnswerNodeProperty
          v-else-if="wfNode.wfComponent.name === 'Answer'" :key="`answer_${wfNode.uuid}`"
          :workflow="workflow" :wf-node="wfNode"
        />
        <ClassifierNodeProperty
          v-else-if="wfNode.wfComponent.name === 'Classifier'" :key="`classifier_${wfNode.uuid}`"
          :workflow="workflow" :ui-workflow="uiWorkflow" :wf-node="wfNode"
        />
        <SwticherNodeProperty
          v-else-if="wfNode.wfComponent.name === 'Switcher'" :key="`switcher_${wfNode.uuid}`"
          :workflow="workflow" :ui-workflow="uiWorkflow" :wf-node="wfNode"
        />
        <TemplateNodeProperty
          v-else-if="wfNode.wfComponent.name === 'Template'" :key="`template_${wfNode.uuid}`"
          :workflow="workflow" :ui-workflow="uiWorkflow" :wf-node="wfNode"
        />
        <KeywordExtractorNodeProperty
          v-else-if="wfNode.wfComponent.name === 'KeywordExtractor'"
          :key="`keyword_${wfNode.uuid}`" :workflow="workflow" :ui-workflow="uiWorkflow" :wf-node="wfNode"
        />
        <DocumentExtractorNodeProperty
          v-else-if="wfNode.wfComponent.name === 'DocumentExtractor'"
          :key="`document_${wfNode.uuid}`" :workflow="workflow" :ui-workflow="uiWorkflow" :wf-node="wfNode"
        />
        <FaqExtractorNodeProperty
          v-else-if="wfNode.wfComponent.name === 'FaqExtractor'" :key="`faq_${wfNode.uuid}`"
          :workflow="workflow" :ui-workflow="uiWorkflow" :wf-node="wfNode"
        />
        <KnowledgeRetrievalNodeProperty
          v-else-if="wfNode.wfComponent.name === 'KnowledgeRetrieval'"
          :key="`knowledge_${wfNode.uuid}`" :workflow="workflow" :ui-workflow="uiWorkflow" :wf-node="wfNode"
        />
        <OpenAiImageNodeProperty
          v-else-if="wfNode.wfComponent.name === 'OpenAiImage'" :key="`openaiimage_${wfNode.uuid}`"
          :workflow="workflow" :ui-workflow="uiWorkflow" :wf-node="wfNode"
        />
        <ImageGeneratorNodeProperty
          v-else-if="wfNode.wfComponent.name === 'ImageGenerator'" :key="`imagegenerator_${wfNode.uuid}`"
          :workflow="workflow" :wf-node="wfNode"
        />
        <GoogleNodeProperty
          v-else-if="wfNode.wfComponent.name === 'Google'" :key="`google_${wfNode.uuid}`"
          :workflow="workflow" :ui-workflow="uiWorkflow" :wf-node="wfNode"
        />
        <HumanFeedbackNodeProperty
          v-else-if="wfNode.wfComponent.name === 'HumanFeedback'" :key="`feedback_${wfNode.uuid}`"
          :workflow="workflow" :ui-workflow="uiWorkflow" :wf-node="wfNode"
        />
        <MailSendNodeProperty
          v-else-if="wfNode.wfComponent.name === 'MailSend'" :key="`mailsend_${wfNode.uuid}`"
          :workflow="workflow" :ui-workflow="uiWorkflow" :wf-node="wfNode"
        />
        <HttpRequestNodeProperty
          v-else-if="wfNode.wfComponent.name === 'HttpRequest'" :key="`httprequest_${wfNode.uuid}`"
          :workflow="workflow" :ui-workflow="uiWorkflow" :wf-node="wfNode"
        />
        <AgentNodeProperty
          v-else-if="wfNode.wfComponent.name === 'Agent'" :key="`agent_${wfNode.uuid}`"
          :workflow="workflow" :wf-node="wfNode"
        />
        <EndNodeProperty
          v-else-if="wfNode.wfComponent.name === 'End'" :key="`end_${wfNode.uuid}`" :workflow="workflow"
          :ui-workflow="uiWorkflow" :wf-node="wfNode"
        />
      </div>
    </div>
    <!-- 右侧属性面板 end -->
  </div>
</template>
