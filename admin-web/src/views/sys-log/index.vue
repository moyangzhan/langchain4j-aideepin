<template>
  <n-card :bordered="false" class="proCard">
    <BasicForm
      :collapsed="false"
      @register="register"
      @submit="handleSubmit"
      @reset="handleReset"
    />

    <BasicTable
      :columns="columns"
      :request="loadDataTable"
      :row-key="(row: SystemLogData) => row.id"
      ref="actionRef"
      :scroll-x="1420"
    />
  </n-card>
</template>

<script lang="ts" setup>
  import { onMounted, reactive, ref } from 'vue'
  import { BasicTable } from '@/components/Table'
  import { BasicForm, FormSchema, useForm } from '@/components/Form/index'
  import api from '@/api/sysLog'
  import { getColumns, sceneLabel, SystemLogData } from './columns'
  import { t } from '@/locales'

  const columns = getColumns()

  // scene dropdown options, loaded from the backend scene vocabulary
  const sceneOptions = reactive<{ label: string; value: string }[]>([])

  const schemas = reactive<FormSchema[]>([
    {
      field: 'scene',
      component: 'NSelect',
      label: t('sysLog.scene'),
      componentProps: {
        placeholder: t('sysLog.scenePlaceholder'),
        options: sceneOptions,
        clearable: true,
        filterable: true,
      },
    },
    {
      field: 'userName',
      component: 'NInput',
      label: t('sysLog.operator'),
      componentProps: {
        placeholder: t('sysLog.operatorPlaceholder'),
        clearable: true,
      },
    },
    {
      field: 'createTime',
      component: 'NDatePicker',
      label: t('sysLog.recordTime'),
      componentProps: {
        type: 'datetimerange',
        clearable: true,
      },
    },
  ])

  const actionRef = ref()

  onMounted(async () => {
    try {
      const resp = await api.scenes()
      const keys: string[] = resp?.data || []
      sceneOptions.push(
        ...keys.map((key) => ({
          label: key === 'sys_config' ? t('sysLog.sceneSysConfigAll') : sceneLabel(key),
          value: key,
        }))
      )
    } catch (e) {
      // ignore on failure, dropdown stays empty
    }
  })

  const [register, { getFieldsValue }] = useForm({
    gridProps: { cols: '1 s:1 m:2 l:3 xl:4 2xl:4' },
    labelWidth: 120,
    schemas,
  })

  const loadDataTable = async (res) => {
    const resp = await api.search({ ...getFieldsValue() }, res)
    return resp.data
  }

  function reloadTable() {
    actionRef.value.reload()
  }

  function handleSubmit(_values: Recordable) {
    reloadTable()
  }

  function handleReset(_values: Recordable) {
    reloadTable()
  }
</script>

<style lang="less" scoped></style>
