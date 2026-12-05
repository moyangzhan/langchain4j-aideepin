<script setup lang='ts'>
import { onActivated, onBeforeUnmount, onMounted, ref } from 'vue'
import { NButton, NIcon, NTag } from 'naive-ui'
import { AlertCircleOutline, CheckmarkCircleOutline, InformationCircleOutline } from '@vicons/ionicons5'
import { useRoute, useRouter } from 'vue-router'
import api from '@/api'
import { t } from '@/locales'

const router = useRouter()
const route = useRoute()
const resetMsg = ref<string>('')
const countdown = ref<number>(5)
const pendingCode = ref<string>('')
const accountLabel = ref<string>('')
const resetting = ref<boolean>(false)
const loadingPreview = ref<boolean>(false)
const previewFailed = ref<boolean>(false)
const done = ref<boolean>(false)
let intervalId: ReturnType<typeof setInterval> | undefined

// 与 naive-ui 默认主题一致的状态色
// Status colours matching the naive-ui default theme
const INFO_COLOR = '#2080f0'
const ERROR_COLOR = '#d03050'
const SUCCESS_COLOR = '#18a058'

const rawCode = route.query.code
const code = Array.isArray(rawCode) ? rawCode[0] : rawCode
if (code)
  pendingCode.value = code

function stopCountdown() {
  if (intervalId) {
    clearInterval(intervalId)
    intervalId = undefined
  }
}

function startCountdown() {
  if (intervalId)
    return
  intervalId = setInterval(() => {
    if (countdown.value <= 1) {
      stopCountdown()
      router.push('/')
    } else {
      countdown.value--
    }
  }, 1000)
}

// 路由被 KeepAlive 缓存时不会触发 unmount，必须同时处理 deactivated
// A KeepAlive-cached route never unmounts, so deactivation must stop the interval too
onBeforeUnmount(stopCountdown)

// 缓存实例重新激活时重新计时，避免展示一个不会再跳转的冻结结果
// Restart the countdown on re-activation so the cached success page is not frozen
onActivated(() => {
  if (done.value) {
    stopCountdown()
    countdown.value = 5
    startCountdown()
  }
})

async function loadPreview() {
  if (!pendingCode.value || loadingPreview.value)
    return
  loadingPreview.value = true
  previewFailed.value = false
  try {
    const result = await api.passwordResetPreview<{ name?: string; email?: string }>(pendingCode.value)
    const name = result.data?.name || ''
    const email = result.data?.email || ''
    accountLabel.value = (name && email) ? t('common.accountLabelNameEmail', { name, email }) : (email || name)
  } catch {
    // code 不存在或已过期：直接以错误态展示，不再给「确认重置」按钮。
    // 不展示后端兜底文案（如「全局异常」），页面文案由前端 locale 决定。
    // Unknown or expired code: show an error state instead of a confirm button.
    // Backend fallback text (e.g. a generic exception message) is not displayed; the copy comes from the frontend locale.
    previewFailed.value = true
  } finally {
    loadingPreview.value = false
  }
}

onMounted(loadPreview)

async function confirmReset() {
  if (!pendingCode.value || resetting.value)
    return
  resetting.value = true
  try {
    await api.passwordReset<string>(pendingCode.value)
    // 成功文案用前端 locale，避免匿名流程被服务端默认语言覆盖
    // Use the frontend locale for success text; anonymous flows fall back to the server default locale
    done.value = true
    resetMsg.value = t('common.passwordResetSuccess')
    pendingCode.value = ''
    startCountdown()
  } catch (error: any) {
    resetMsg.value = error?.message || t('common.passwordResetFailFallback')
  } finally {
    resetting.value = false
  }
}
</script>

<template>
  <div class="flex h-full items-center justify-center p-6">
    <div class="flex w-full max-w-md flex-col gap-6">
      <div v-if="done">
        <div class="flex items-start gap-2">
          <NIcon :component="CheckmarkCircleOutline" :color="SUCCESS_COLOR" size="22" class="mt-1 shrink-0" />
          <h1 class="text-2xl font-semibold leading-8">
            {{ t('common.passwordResetDoneTitle') }}
          </h1>
        </div>
        <p class="mt-3 text-sm leading-6 text-gray-500 dark:text-gray-400">
          {{ t('common.passwordResetCountdownDesc', { msg: resetMsg, seconds: countdown }) }}
        </p>
      </div>

      <div v-else-if="loadingPreview">
        <div class="flex items-start gap-2">
          <NIcon :component="InformationCircleOutline" :color="INFO_COLOR" size="22" class="mt-1 shrink-0" />
          <h1 class="text-2xl font-semibold leading-8">
            {{ t('common.passwordResetPendingTitle') }}
          </h1>
        </div>
        <p class="mt-3 text-sm leading-6 text-gray-500 dark:text-gray-400">
          {{ t('common.passwordResetLoading') }}
        </p>
      </div>

      <div v-else-if="previewFailed || !pendingCode">
        <div class="flex items-start gap-2">
          <NIcon :component="AlertCircleOutline" :color="ERROR_COLOR" size="22" class="mt-1 shrink-0" />
          <h1 class="text-2xl font-semibold leading-8">
            {{ t('common.passwordResetInvalidTitle') }}
          </h1>
        </div>
        <p class="mt-3 text-sm leading-6 text-gray-500 dark:text-gray-400">
          {{ t('common.passwordResetInvalidDesc') }}
        </p>
        <NButton type="primary" size="large" block class="mt-8" @click="router.push('/')">
          {{ t('common.passwordResetBackHome') }}
        </NButton>
      </div>

      <div v-else>
        <div class="flex items-start gap-2">
          <NIcon :component="InformationCircleOutline" :color="INFO_COLOR" size="22" class="mt-1 shrink-0" />
          <h1 class="text-2xl font-semibold leading-8">
            {{ t('common.passwordResetPendingTitle') }}
          </h1>
        </div>
        <p class="mt-3 text-sm leading-6 text-gray-500 dark:text-gray-400">
          {{ t('common.passwordResetPendingDesc', { account: accountLabel }) }}
        </p>
        <p class="mt-1 text-sm leading-6 text-gray-500 dark:text-gray-400">
          {{ t('common.passwordResetEffectHint') }}
        </p>
        <NTag v-if="resetMsg" type="error" class="mt-4" :bordered="false">
          {{ resetMsg }}
        </NTag>
        <NButton type="primary" size="large" block class="mt-10" :loading="resetting" @click="confirmReset">
          {{ t('common.passwordResetConfirm') }}
        </NButton>
      </div>
    </div>
  </div>
</template>
