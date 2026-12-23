<template>
  <n-alert v-if="items.length" type="error" :bordered="false" class="credential-banner">
    <div class="font-bold">{{ t('credential.bannerTitle') }}</div>
    <div>{{ t('credential.bannerDesc') }}</div>
    <ul class="credential-banner-list">
      <li v-for="item in items" :key="item.type + item.name">
        {{ item.labelKey ? t(item.labelKey) : item.name }}
      </li>
    </ul>
    <div>
      <n-button size="small" type="error" secondary @click="goReencrypt">
        {{ t('credential.goReencrypt') }}
      </n-button>
    </div>
  </n-alert>
</template>

<script lang="ts" setup>
  import { onMounted, watch } from 'vue'
  import { useRoute, useRouter } from 'vue-router'
  import { useCredentialInvalid } from '@/hooks/web/useCredentialInvalid'
  import { t } from '@/locales'

  const { items, load } = useCredentialInvalid()
  const route = useRoute()
  const router = useRouter()

  function goReencrypt() {
    router.push('/system/credential')
  }

  onMounted(load)
  watch(
    () => route.path,
    () => {
      load()
    }
  )
</script>

<style scoped lang="less">
  .credential-banner-list {
    margin: 6px 0;
    padding-left: 18px;
  }
</style>
