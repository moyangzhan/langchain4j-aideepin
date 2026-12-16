<script lang="ts" setup>
import { computed, h, ref, watch } from 'vue'
import { NButton, NDropdown, NTag, useMessage } from 'naive-ui'
import { ApiKeyModal, HoverButton, SvgIcon } from '@/components/common'
import { emptyWorkflowInfo } from '@/utils/functions'
import { useAuthStore, useUserStore, useWfStore } from '@/store'
import api from '@/api'
import { t } from '@/locales'
interface Props {
  workflow: Workflow.WorkflowInfo
  viewType: string
}
interface Emit {
  (ev: 'showView', type: string): void
}
const props = withDefaults(defineProps<Props>(), {
  workflow: () => emptyWorkflowInfo(),
  viewType: 'instanceList',
})
const emit = defineEmits<Emit>()
const ms = useMessage()
const wfStore = useWfStore()
const authStore = useAuthStore()
const userStore = useUserStore()
const showViewType = ref<string>(props.viewType)
watch(() => props.viewType, (val) => {
  showViewType.value = val
})
const submitting = ref<boolean>(false)
const showApiKeyModal = ref(false)

const startNodeUserInputs = computed(() => {
  const startNode = props.workflow.nodes?.find(n => n.wfComponent?.name === 'Start')
  return startNode?.inputConfig?.user_inputs ?? []
})
const options = computed(() => {
  const mine = props.workflow.userUuid === userStore.userInfo.uuid
  const common = [
    {
      label: mine ? t('common.edit') : t('common.view'),
      key: 'edit',
      icon: renderIcon(mine ? 'carbon:edit' : 'carbon:information'),
    },
  ]
  if (authStore.token) {
    common.push({
      label: t('workflow.copyLabel'),
      key: 'copy',
      icon: renderIcon('ri:file-copy-2-line'),
    })
  }
  common.push({
    label: t('extApi.apiAccess'),
    key: 'api',
    icon: renderIcon('carbon:api'),
  })
  return common
})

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

function toogleView() {
  if (!authStore.checkLoginOrShow())
    return
  showViewType.value = showViewType.value === 'instanceList' ? 'workflowDefine' : 'instanceList'
  emit('showView', showViewType.value)
}

function showEditView() {
  if (!authStore.checkLoginOrShow())
    return
  wfStore.setShowCreateView(true, props.workflow.uuid)
}

async function onCopy() {
  const loadingMsg = ms.loading(t('workflow.copying'), { duration: 0 })
  try {
    const { data: newWorkflow } = await api.workflowCopy(props.workflow.uuid)
    wfStore.selectedType = 'mine'
    wfStore.addWorkflowAndActive(newWorkflow)
    if (newWorkflow.warnings?.length) {
      wfStore.markNodeWarnings(newWorkflow.uuid, new Map(
        newWorkflow.warnings.map((warning: Workflow.WorkflowNodeWarning) => [warning.nodeUuid, warning.reason]),
      ))
    }
    if (newWorkflow.inaccessibleValuesCleared)
      ms.warning(t('workflow.copyWithoutInaccessibleValues'), { duration: 10000, closable: true })
    else
      ms.success(t('workflow.copySuccess'))
  } catch (e: any) {
    ms.error(e?.message || e)
  } finally {
    loadingMsg.destroy()
  }
}

async function handleSelect(key: string | number) {
  if (submitting.value)
    return
  submitting.value = true
  try {
    if (key === 'edit')
      showEditView()
    else if (key === 'copy')
      await onCopy()
    else if (key === 'api')
      extApiKey()
  } catch (e: any) {
    ms.error(e)
  } finally {
    submitting.value = false
  }
}

function extApiKey() {
  showApiKeyModal.value = true
}
</script>

<template>
  <header
    class="sticky top-0 left-0 z-30 border-b dark:border-neutral-800 bg-white/80 dark:bg-black/20 backdrop-blur"
  >
    <div class="relative flex items-center justify-between max-w-screen-xl px-4 m-auto h-10">
      <div class="flex items-center">
        <p class="text-sm">
          {{ workflow?.title ?? '' }}
        </p>
      </div>
      <div class="flex items-center">
        <HoverButton
          placement="left" class="w-[70px] mr-2"
          :tooltip="showViewType === 'instanceList' ? t('workflow.switchToFlow') : t('workflow.switchToRequestList')" @click="toogleView()"
        >
          <div class="text-xl flex items-center space-x-2">
            <NTag v-if="showViewType === 'instanceList'" round :bordered="false" :style="{ cursor: 'pointer' }">
              {{ t('workflow.flowDefine') }}
              <template #avatar>
                <SvgIcon class="text-xl" icon="carbon:flow" />
              </template>
            </NTag>
            <NTag v-if="showViewType !== 'instanceList'" round :bordered="false" :style="{ cursor: 'pointer' }">
              {{ t('workflow.requestList') }}
              <template #avatar>
                <SvgIcon class="text-xl" icon="si:align-left-detailed-line" />
              </template>
            </NTag>
          </div>
        </HoverButton>
        <NDropdown :options="options" class="mr-2" @select="handleSelect">
          <NButton quaternary circle size="small">
            <template #icon>
              <SvgIcon icon="ri:more-fill" />
            </template>
          </NButton>
        </NDropdown>
      </div>
    </div>
    <ApiKeyModal v-model:show="showApiKeyModal" type="workflow" :uuid="workflow?.uuid ?? ''" :title="workflow?.title || t('workflow.workflowLabel')" :wf-input-defs="startNodeUserInputs" />
  </header>
</template>
