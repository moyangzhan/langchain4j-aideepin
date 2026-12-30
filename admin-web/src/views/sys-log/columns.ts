import { h, ref } from 'vue'
import { NTag } from 'naive-ui'
import { BasicColumn } from '@/components/Table'
import { t } from '@/locales'

export interface SystemLogData {
  id: string
  userId: string
  userName?: string
  scene: string
  beforeValue?: string
  afterValue?: string
  remark?: string
  duration: number
  createTime: string
}

/**
 * 场景的可读名称：已知场景翻译，sys_config:xxx 保留原始后缀，其他场景原样展示
 * Human-readable scene label: known scenes are translated, sys_config:xxx keeps its suffix
 * and unknown scenes are shown as-is
 */
export function sceneLabel(scene: string): string {
  if (scene === 'server_startup') {
    return t('sysLog.sceneStartup')
  }
  if (scene === 'server_shutdown') {
    return t('sysLog.sceneShutdown')
  }
  if (scene === 'credential_reencrypt') {
    return t('sysLog.sceneCredentialReencrypt')
  }
  if (scene === 'sys_config') {
    return t('sysLog.sceneSysConfig')
  }
  if (scene?.startsWith('sys_config:')) {
    return `${t('sysLog.sceneSysConfig')}: ${scene.substring('sys_config:'.length)}`
  }
  return scene || '-'
}

export function getColumns(): BasicColumn<SystemLogData>[] {
  const expandedRemarks = ref(new Set<string>())

  function toggleRemark(id: string) {
    const ids = expandedRemarks.value
    if (ids.has(id)) {
      ids.delete(id)
    } else {
      ids.add(id)
    }
  }

  return [
    {
      title: 'id',
      key: 'id',
      width: 70,
    },
    {
      title: t('sysLog.recordTime'),
      key: 'createTime',
      width: 180,
    },
    {
      title: t('sysLog.scene'),
      key: 'scene',
      width: 160,
      render(row) {
        return h(NTag, { size: 'small', bordered: false }, { default: () => sceneLabel(row.scene) })
      },
    },
    {
      title: t('sysLog.operator'),
      key: 'operator',
      width: 100,
      render(row) {
        const userId = Number(row.userId)
        if (userId === -1) {
          return t('sysLog.operatorSystem')
        }
        if (!userId) {
          return t('sysLog.operatorUnspecified')
        }
        return row.userName || row.userId
      },
    },
    {
      title: t('sysLog.duration'),
      key: 'duration',
      width: 110,
      render(row) {
        if (row.duration > 1000) {
          return `${Number((row.duration / 1000).toFixed(1))} s`
        }
        return `${row.duration} ms`
      },
    },
    {
      title: t('sysLog.remark'),
      key: 'remark',
      width: 360,
      render(row) {
        if (!row.remark) {
          return '-'
        }
        const id = String(row.id)
        const expanded = expandedRemarks.value.has(id)
        const style = expanded
          ? {
              whiteSpace: 'pre-wrap',
              wordBreak: 'break-all',
              cursor: 'pointer',
            }
          : {
              display: '-webkit-box',
              WebkitBoxOrient: 'vertical',
              WebkitLineClamp: 2,
              overflow: 'hidden',
              wordBreak: 'break-all',
              cursor: 'pointer',
            }
        return h('div', { style, onClick: () => toggleRemark(id) }, row.remark)
      },
    },
    {
      title: t('sysLog.beforeValue'),
      key: 'beforeValue',
      width: 220,
    },
    {
      title: t('sysLog.afterValue'),
      key: 'afterValue',
      width: 220,
    },
  ]
}
