import { http } from '@/utils/http/axios'

function search(data, params: { current: number; size: number }) {
  return http.request({
    url: `/admin/sys-log/search?currentPage=${params.current}&pageSize=${params.size}`,
    method: 'post',
    data,
  })
}

function scenes() {
  return http.request({
    url: `/admin/sys-log/scenes`,
    method: 'get',
  })
}

export default {
  search,
  scenes,
}
