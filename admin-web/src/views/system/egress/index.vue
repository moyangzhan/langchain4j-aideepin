<template>
  <div>
    <n-alert type="info" :bordered="true">
      <div>{{ t('egressPolicy.tip') }}</div>
      <n-collapse class="mt-2">
        <n-collapse-item :title="t('egressPolicy.rulesTitle')" name="rules">
          <div class="rules-text">{{ t('egressPolicy.rulesIntro') }}</div>
          <ol class="rules-list list-decimal">
            <li v-for="item in tList('workflow.componentConfigRuleItems')" :key="item">
              {{ item }}
            </li>
          </ol>
          <div class="rules-text">{{ t('workflow.componentConfigHostLabel') }}</div>
          <ul class="rules-list list-disc">
            <li v-for="item in tList('workflow.componentConfigHostItems')" :key="item">
              {{ item }}
            </li>
          </ul>
          <div class="rules-text">{{ t('workflow.componentConfigHostMatch') }}</div>
          <div class="rules-text">{{ t('workflow.componentConfigNoteLabel') }}</div>
          <ul class="rules-list list-disc">
            <li v-for="item in tList('workflow.componentConfigNoteItems')" :key="item">
              {{ item }}
            </li>
          </ul>
        </n-collapse-item>
      </n-collapse>
    </n-alert>
    <n-card
      :bordered="false"
      size="small"
      class="proCard mt-3"
      :title="t('egressPolicy.pageTitle')"
    >
      <n-form :label-width="120" :model="formValue">
        <n-form-item :label="t('egressPolicy.scope')">
          <div style="width: 320px">
            <n-select v-model:value="formValue.scope" :options="scopeOptions" />
            <div class="field-hint">{{ scopeDescription }}</div>
          </div>
        </n-form-item>
        <n-form-item :label="t('egressPolicy.allowHosts')">
          <div style="width: 480px">
            <n-dynamic-tags v-model:value="formValue.allowHosts" />
            <div class="field-hint">{{ t('egressPolicy.allowHostsHint') }}</div>
          </div>
        </n-form-item>
        <n-form-item :label="t('egressPolicy.allowPorts')">
          <div style="width: 480px">
            <n-dynamic-tags v-model:value="formValue.allowPorts" />
            <div class="field-hint">{{ t('egressPolicy.allowPortsHint') }}</div>
          </div>
        </n-form-item>
        <n-form-item :label="t('egressPolicy.denyHosts')">
          <div style="width: 480px">
            <n-dynamic-tags v-model:value="formValue.denyHosts" />
            <div class="field-hint">{{ t('egressPolicy.denyHostsHint') }}</div>
          </div>
        </n-form-item>
        <n-form-item :label="t('egressPolicy.denyPorts')">
          <div style="width: 480px">
            <n-dynamic-tags v-model:value="formValue.denyPorts" />
          </div>
        </n-form-item>
        <n-form-item>
          <n-button type="primary" :loading="saving" @click="save">
            {{ t('egressPolicy.save') }}
          </n-button>
        </n-form-item>
      </n-form>
    </n-card>
  </div>
</template>

<script lang="ts" setup>
  import { computed, onMounted, reactive, ref } from 'vue'
  import { useMessage } from 'naive-ui'
  import api from '@/api/sysConfig.js'
  import { t, tList } from '@/locales'

  const CONFIG_KEY = 'model_output_url_acl'

  const message = useMessage()
  const saving = ref(false)
  const formValue = reactive({
    scope: 'public',
    allowHosts: [] as string[],
    allowPorts: [] as string[],
    denyHosts: [] as string[],
    denyPorts: [] as string[],
  })

  const scopeOptions = [
    { label: 'public', value: 'public' },
    { label: 'all', value: 'all' },
    { label: 'private', value: 'private' },
    { label: 'none', value: 'none' },
  ]

  const scopeDescription = computed(() => t(`egressPolicy.scopeDesc.${formValue.scope}`))

  async function reloadConfig() {
    const { records } = await api.search({ keyword: CONFIG_KEY }, 1, 100)
    const row = records.find((item) => item.name === CONFIG_KEY)
    if (!row) {
      return
    }
    const value = JSON.parse(row.value)
    formValue.scope = value.acl_request_scope || 'public'
    formValue.allowHosts = value.acl_allow_hosts || []
    formValue.denyHosts = value.acl_deny_hosts || []
    formValue.allowPorts = (value.acl_allow_ports || []).map(String)
    formValue.denyPorts = (value.acl_deny_ports || []).map(String)
  }

  function parsePorts(tags: string[]): number[] | null {
    const ports: number[] = []
    for (const tag of tags) {
      const port = Number(tag)
      if (!Number.isInteger(port) || port < 1 || port > 65535) {
        message.error(t('egressPolicy.portsInvalid'))
        return null
      }
      if (!ports.includes(port)) {
        ports.push(port)
      }
    }
    return ports
  }

  async function save() {
    const allowPorts = parsePorts(formValue.allowPorts)
    const denyPorts = parsePorts(formValue.denyPorts)
    if (null == allowPorts || null == denyPorts) {
      return
    }
    saving.value = true
    try {
      await api.saveModelOutputUrlAcl({
        name: CONFIG_KEY,
        value: JSON.stringify({
          acl_request_scope: formValue.scope,
          acl_allow_protocols: ['http', 'https'],
          acl_allow_hosts: formValue.allowHosts,
          acl_allow_ports: allowPorts,
          acl_deny_hosts: formValue.denyHosts,
          acl_deny_ports: denyPorts,
        }),
      })
      message.success(t('common.updateSuccess'))
      await reloadConfig()
    } finally {
      saving.value = false
    }
  }

  onMounted(() => {
    reloadConfig()
  })
</script>

<style lang="less" scoped>
  .field-hint {
    margin-top: 4px;
    font-size: 12px;
    color: #999;
  }

  .rules-text {
    margin-top: 6px;
    font-size: 12px;
    color: #999;
  }

  .rules-list {
    margin: 2px 0 0;
    padding-left: 18px;
    font-size: 12px;
    color: #999;
  }
</style>
