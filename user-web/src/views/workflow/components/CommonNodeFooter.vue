<script setup lang="ts">
import { computed } from 'vue'
import { NTooltip } from 'naive-ui'
import { useWfStore } from '@/store'
import { SvgIcon } from '@/components/common'

const props = defineProps<Props>()
interface Props {
  wfNode: Workflow.WorkflowNode
}

const wfStore = useWfStore()
const issue = computed(() => wfStore.getNodeError(props.wfNode.workflowUuid, props.wfNode.uuid))
const level = computed(() => wfStore.getNodeErrorLevel(props.wfNode.workflowUuid, props.wfNode.uuid))
const footerClass = computed(() => level.value === 'warning'
  ? 'border-yellow-300 bg-yellow-50 text-yellow-700'
  : 'border-red-300 bg-red-50 text-red-600')
</script>

<template>
  <NTooltip v-if="issue" trigger="hover" placement="bottom" style="max-width: 360px">
    <template #trigger>
      <div class="node-footer" :class="footerClass">
        <SvgIcon class="shrink-0 mr-1" icon="ri:error-warning-fill" />
        <span class="truncate">{{ issue }}</span>
      </div>
    </template>
    {{ issue }}
  </NTooltip>
</template>

<style scoped>
.node-footer {
  display: flex;
  align-items: center;
  margin-top: 6px;
  padding: 4px 6px;
  border-top-width: 1px;
  border-radius: 4px;
  font-size: 12px;
  font-weight: 400;
  line-height: 1.4;
  text-align: left;
}
</style>
