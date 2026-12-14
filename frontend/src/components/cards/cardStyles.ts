/** Shared active/inactive button classes for toggleable insectary card choices. */
export const choiceButtonClass = (on: boolean) =>
  on ? 'border-brand bg-brand text-white' : 'border-stone-300 bg-surface text-stone-800 active:bg-stone-100'
