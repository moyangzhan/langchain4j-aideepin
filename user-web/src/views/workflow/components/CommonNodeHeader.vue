<script setup lang="ts">
import { computed, h } from 'vue'
import { NDropdown, NTooltip } from 'naive-ui'
import { SvgIcon } from '@/components/common'
import { getIconByComponentName, getIconClassByComponentName } from '@/utils/workflow-util'
import { useWfStore } from '@/store'
import { t } from '@/locales'
const props = defineProps<Props>()
const options = [
  {
    label: t('common.delete'),
    key: 'delete',
    icon: renderIcon('ri:delete-bin-line'),
  },
]
interface Props {
  wfNode: Workflow.WorkflowNode
}
const wfStore = useWfStore()
const nodeError = computed(() => wfStore.getNodeError(props.wfNode.workflowUuid, props.wfNode.uuid))
const nodeErrorLevel = computed(() => wfStore.getNodeErrorLevel(props.wfNode.workflowUuid, props.wfNode.uuid))
const headerClass = computed(() => {
  if (!nodeError.value)
    return ''
  return nodeErrorLevel.value === 'warning'
    ? 'wf-node-warning bg-yellow-50 text-yellow-700 rounded-md'
    : 'wf-node-failed bg-red-50 text-red-600 rounded-md'
})
const iconClass = computed(() => nodeErrorLevel.value === 'warning' ? 'text-yellow-500' : 'text-red-500')

function renderIcon(icon: string) {
  return () => {
    return h(
      SvgIcon,
      {
        icon,
        class: 'text-base cursor-pointer',
      })
  }
}

function handleSelect(key: string | number) {
  if (key === 'delete') {
    console.log('delete node', key)
    wfStore.deleteNode(props.wfNode.workflowUuid, props.wfNode.uuid)
  }
}
</script>

<template>
  <div
    class="relative w-full flex border-b divide-gray-400 py-3 mb-3 font-bold text-base text-center items-center justify-start"
    :class="headerClass"
  >
    <div class="w-6 mr-2 flex items-center justify-center">
      <SvgIcon
        class="block text-xl" :class="getIconClassByComponentName(wfNode.wfComponent.name)"
        :icon="getIconByComponentName(wfNode.wfComponent.name)"
      />
    </div>
    <div v-if="nodeError" class="flex items-center">
      <NTooltip trigger="hover" placement="top" style="max-width: 360px">
        <template #trigger>
          <SvgIcon class="mr-1 cursor-pointer" :class="iconClass" icon="ri:error-warning-fill" />
        </template>
        {{ nodeError }}
      </NTooltip>
    </div>
    <div class="absolute left-1/2 top-1/2 -translate-x-1/2 -translate-y-1/2 max-w-[60%] max-h-6 overflow-hidden text-nowrap">
      {{ wfNode.title }}
    </div>
    <div class="absolute right-0 top-1/2 -translate-y-1/2">
      <NDropdown v-if="wfNode.wfComponent.name !== 'Start'" :options="options" @select="handleSelect">
        <SvgIcon class="cursor-pointer" icon="ri:more-fill" />
      </NDropdown>
    </div>
  </div>
</template>
