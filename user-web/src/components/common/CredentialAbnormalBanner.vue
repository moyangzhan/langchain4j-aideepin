<script lang="ts" setup>
import { ref, watch } from 'vue'
import { NAlert } from 'naive-ui'
import api from '@/api'
import { useAuthStore } from '@/store'
import { t } from '@/locales'

const authStore = useAuthStore()
const abnormal = ref(false)

async function load() {
  if (!authStore.token) {
    abnormal.value = false
    return
  }
  try {
    const res = await api.fetchCredentialAbnormal<{ abnormal: boolean }>()
    abnormal.value = Boolean(res.data?.abnormal)
  } catch (e) {
    abnormal.value = false
  }
}

watch(
  () => authStore.token,
  () => {
    load()
  },
  { immediate: true },
)
</script>

<template>
  <NAlert v-if="abnormal" type="warning" :bordered="false" class="credential-abnormal-banner">
    {{ t('credential.systemAbnormalBanner') }}
  </NAlert>
</template>

<style scoped>
  .credential-abnormal-banner {
    border-radius: 0;
  }
</style>
