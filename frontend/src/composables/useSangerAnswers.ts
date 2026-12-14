import { computed, ref } from 'vue'
import { api, ApiError } from '../lib/api'
import { errorText } from '../lib/notice'

export interface ResponseText {
  verdict: 'agree' | 'disagree' | null
  comment: string
}
export type Answer = ResponseText & { revision: number }
interface Change extends ResponseText {
  id: string
  failure?: { conflict: boolean; message: string }
}

export function useSangerAnswers() {
  const confirmed = ref<Record<string, Answer>>({})
  const queue = ref<Change[]>([])
  const sending = ref(false)
  const failed = computed(() => queue.value.find(item => item.failure))
  const outstanding = computed(() => queue.value.length)
  // Show the latest choice immediately. A late acknowledgement must never replace a newer edit.
  const answers = computed(() => {
    const map: Record<string, ResponseText> = { ...confirmed.value }
    for (const item of queue.value) map[item.id] = item
    return map
  })

  async function flush() {
    if (sending.value) return
    sending.value = true
    try {
      while (queue.value.length) {
        // A failed card blocks only its own later edits, including Undo.
        const blocked = new Set(queue.value.filter(item => item.failure).map(item => item.id))
        const i = queue.value.findIndex(item => !blocked.has(item.id))
        if (i < 0) break
        const change = queue.value[i]
        const { id, verdict, comment } = change
        const revision = confirmed.value[id]?.revision ?? 0
        try {
          confirmed.value[id] = await api<Answer>('research/sanger', {
            method: 'POST', body: { id, verdict, comment, revision },
          })
          queue.value.splice(i, 1)
        } catch (e) {
          change.failure = { conflict: e instanceof ApiError && e.status === 409, message: errorText(e) }
        }
      }
    } finally { sending.value = false }
  }

  function enqueue(id: string, { verdict, comment }: ResponseText) {
    queue.value.push({ id, verdict, comment })
    void flush()
  }

  function retry() {
    if (!failed.value || failed.value.failure?.conflict) return
    delete failed.value.failure
    void flush()
  }

  return { confirmed, answers, outstanding, failed, enqueue, retry }
}
