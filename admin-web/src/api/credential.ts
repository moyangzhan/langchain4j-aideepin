import { http } from '@/utils/http/axios'

function invalid() {
  return http.request({
    url: '/admin/credential/invalid',
    method: 'get',
  })
}

function preview(data: { oldKey: string }) {
  return http.request({
    url: '/admin/credential/reencrypt/preview',
    method: 'post',
    data,
    timeout: 5 * 60 * 1000,
  })
}

function reencrypt(data: { oldKey: string }) {
  return http.request({
    url: '/admin/credential/reencrypt',
    method: 'post',
    data,
    timeout: 5 * 60 * 1000,
  })
}

export default {
  invalid,
  preview,
  reencrypt,
}
