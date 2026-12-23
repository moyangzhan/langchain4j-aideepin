<template>
  <div>
    <n-alert type="info" :bordered="true">
      <div>{{ t('credential.reencryptHint') }}</div>
      <ul class="credential-list">
        <li v-for="point in hintPoints" :key="point">{{ point }}</li>
      </ul>
    </n-alert>
    <n-card :bordered="false" size="small" class="proCard mt-3" :title="t('credential.pageTitle')">
      <n-steps :current="currentStep" class="mb-5">
        <n-step :title="t('credential.step1Title')" :description="t('credential.step1Desc')" />
        <n-step :title="t('credential.step2Title')" :description="t('credential.step2Desc')" />
        <n-step :title="t('credential.step3Title')" :description="t('credential.step3Desc')" />
      </n-steps>
      <n-form inline :show-feedback="false">
        <n-form-item :label="t('credential.oldKeyLabel')">
          <n-input
            v-model:value="oldKey"
            type="password"
            show-password-on="click"
            :placeholder="t('credential.oldKeyPlaceholder')"
            style="width: 280px"
          />
        </n-form-item>
        <n-form-item>
          <n-button
            type="primary"
            :loading="previewing || reencrypting"
            :disabled="!oldKey"
            @click="openConfirm"
          >
            {{ reencrypting ? t('credential.runningButton') : t('credential.previewButton') }}
          </n-button>
        </n-form-item>
      </n-form>

      <n-alert v-if="invalidItems.length" type="error" :bordered="true" class="mt-3">
        <div class="font-bold">{{ t('credential.invalidTitle') }}</div>
        <ul class="credential-list">
          <li v-for="item in invalidItems" :key="item.type + item.name">
            {{ item.labelKey ? t(item.labelKey) : item.name }}
          </li>
        </ul>
      </n-alert>

      <n-alert v-if="result" type="success" :bordered="true" class="mt-3">
        <div class="font-bold">{{ resultTitleText }}</div>
        <ul class="credential-list">
          <li>{{ t('credential.resultPlatforms') }}: {{ result.modelPlatforms }}</li>
          <li>{{ t('credential.resultSysConfigs') }}: {{ result.sysConfigs }}</li>
          <li>{{ t('credential.resultMailPasswords') }}: {{ result.mailPasswords }}</li>
          <li>{{ t('credential.resultMcpParams') }}: {{ result.mcpParams }}</li>
          <li>{{ t('credential.resultExtApiKeys') }}: {{ result.extApiKeys }}</li>
        </ul>
        <div>{{ t('credential.resultTail') }}</div>
      </n-alert>

      <n-alert v-if="result && result.failed" type="warning" :bordered="true" class="mt-3">
        {{ t('credential.failedHint') }}
      </n-alert>
    </n-card>

    <n-modal
      v-model:show="showConfirm"
      preset="card"
      :title="t('credential.modalTitle')"
      style="width: 480px"
    >
      <div class="font-bold">{{ t('credential.scopeTitle') }}</div>
      <ul v-if="scope && scope.total" class="credential-list mt-2">
        <li>{{ t('credential.resultPlatforms') }}: {{ scope.modelPlatforms }}</li>
        <li>{{ t('credential.resultSysConfigs') }}: {{ scope.sysConfigs }}</li>
        <li>{{ t('credential.resultMailPasswords') }}: {{ scope.mailPasswords }}</li>
        <li>{{ t('credential.resultMcpParams') }}: {{ scope.mcpParams }}</li>
        <li>{{ t('credential.resultExtApiKeys') }}: {{ scope.extApiKeys }}</li>
      </ul>
      <n-alert v-else type="warning" :bordered="true" class="mt-2">
        {{ t('credential.scopeEmpty') }}
      </n-alert>
      <template #footer>
        <n-space justify="end">
          <n-button @click="showConfirm = false">{{ t('common.cancel') }}</n-button>
          <n-button
            type="primary"
            :disabled="!scope || !scope.total"
            :loading="reencrypting"
            @click="confirmReencrypt"
          >
            {{ t('credential.confirmButton') }}
          </n-button>
        </n-space>
      </template>
    </n-modal>
  </div>
</template>

<script lang="ts" setup>
  import { computed, onMounted, ref } from 'vue'
  import api from '@/api/credential.js'
  import { useCredentialInvalid } from '@/hooks/web/useCredentialInvalid'
  import { t } from '@/locales'

  const oldKey = ref('')
  const previewing = ref(false)
  const reencrypting = ref(false)
  const showConfirm = ref(false)
  const scope = ref<any>(null)
  const result = ref<any>(null)
  const { items: invalidItems, load: loadInvalid } = useCredentialInvalid()

  const hintPoints = [t('credential.reencryptHintPoint1'), t('credential.reencryptHintPoint2')]

  const resultTitleText = computed(() => {
    const r = result.value
    return t('credential.resultTitle', {
      total: r?.total ?? 0,
      skipped: r?.skipped ?? 0,
      failed: r?.failed ?? 0,
    })
  })

  const currentStep = computed(() => {
    if (result.value) {
      return 3
    }
    return invalidItems.value.length ? 2 : 1
  })

  async function openConfirm() {
    previewing.value = true
    try {
      const res = await api.preview({ oldKey: oldKey.value })
      if (res.success && res.data) {
        scope.value = res.data
        showConfirm.value = true
      }
    } finally {
      previewing.value = false
    }
  }

  async function confirmReencrypt() {
    showConfirm.value = false
    reencrypting.value = true
    try {
      result.value = (await api.reencrypt({ oldKey: oldKey.value })).data
      oldKey.value = ''
      await loadInvalid()
      window['$message'].success(t('credential.finishToast'))
    } finally {
      reencrypting.value = false
    }
  }

  onMounted(loadInvalid)
</script>

<style scoped lang="less">
  .credential-list {
    margin: 6px 0 0;
    padding-left: 18px;
    list-style: disc;
  }
</style>
