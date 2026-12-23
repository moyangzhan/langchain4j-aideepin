import { ref } from 'vue'
import api from '@/api/credential.js'

export interface CredentialInvalidItem {
  type: string
  name: string
  /** Locale key for a friendly label (encrypted sys_config rows); absent for other names. */
  labelKey?: string
}

/**
 * Locale keys for the encrypted sys_config rows, named the way the admin console names
 * the related settings pages; anything unmapped (future config rows, model platforms)
 * keeps its own name.
 */
const CONFIG_ROW_LABELS: Record<string, string> = {
  storage_location_ali_oss: 'credential.invalidStorageOss',
  google_setting: 'credential.invalidGoogleSearch',
}

/**
 * Locale keys for the credential surfaces reported as one aggregate item (type == name);
 * model platform items keep the platform name as their label.
 */
const SURFACE_LABELS: Record<string, string> = {
  mail_password: 'credential.invalidMailPassword',
  mcp_preset_params: 'credential.invalidMcpPresetParams',
  mcp_params: 'credential.invalidMcpParams',
  ext_api_key: 'credential.invalidExtApiKey',
}

const items = ref<CredentialInvalidItem[]>([])

/**
 * Shared inventory of credentials that fail to decrypt: one detection result reused by the
 * global banner and the re-encryption page, so a finished re-encryption clears both at once. Items keep their
 * raw name plus a labelKey; the label is translated at render time so a locale switch
 * needs no refetch.
 */
export function useCredentialInvalid() {
  async function load() {
    try {
      const invalid: CredentialInvalidItem[] = (await api.invalid()).data || []
      items.value = invalid.map((item) => ({
        ...item,
        labelKey: CONFIG_ROW_LABELS[item.name] || SURFACE_LABELS[item.type],
      }))
    } catch (e) {
      // Keep the previous list on a transient failure: an empty list would hide
      // the banner and falsely signal that every credential is fine.
      console.warn('Failed to load the invalid-credential inventory', e)
    }
  }
  return { items, load }
}
