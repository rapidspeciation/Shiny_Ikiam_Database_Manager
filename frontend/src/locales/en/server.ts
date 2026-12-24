// Messages that come from the server (errors, notices), shown through errorText.
// Keyed by the server's exact Spanish message (server/*.mjs). Messages with a
// variable part (e.g. «Valor no válido en Sex») come with a descriptor and
// their templates are in server-built.ts; most other server messages are
// already in English.
export default {
  // server/batch.mjs
  'Origen de escritura desconocido': 'Unknown write origin',
  'Este ID de solicitud pertenece a otra persona': 'This request ID belongs to another person',
  'El intento anterior aún se está confirmando; vuelve a intentarlo en un momento':
    'The previous attempt is still being confirmed; try again in a moment',
  'No hay nada que guardar': 'There is nothing to save',
  'La app se está reiniciando; vuelve a guardar en un minuto': 'The app is restarting; save again in a minute',
  'No se pudo confirmar la escritura en Google Sheets': 'The write to Google Sheets could not be confirmed',
  'No se pudo verificar la escritura en Google Sheets': 'The write to Google Sheets could not be verified',
  'Algunos cambios necesitan revisión; no se guardó nada': 'Some changes need review; nothing was saved',
  // server/holds.mjs
  'Falta la tarjeta': 'The card is missing',
  'Solo se reservan Insectary IDs': 'Only Insectary IDs can be held',
  'Insectary ID no válido': 'Invalid Insectary ID',
  // server/grid.mjs, server/index.mjs, server/schema.mjs
  'El ID inicial debe ser como CAM078277 o FS00001234': 'The first ID must look like CAM078277 or FS00001234',
  'Hoja desconocida': 'Unknown sheet',
  // server/search.mjs
  'Rango de filas no válido': 'Invalid range of rows',
  'Los valores deben ser un objeto': 'The values must be an object',
  // server/history.mjs
  'No se encontró ese guardado en el historial': 'That save was not found in the history',
  'Elige al menos un cambio para deshacer': 'Choose at least one change to undo',
  'Un guardado elegido no existe': 'A chosen save does not exist',
  'Solo se deshacen guardados confirmados en Google Sheets': 'Only saves confirmed in Google Sheets can be undone',
  'Esos cambios ya están deshechos': 'Those changes are already undone',
  // server/insectaryId.mjs
  'Escribe el Insectary ID actual y el correcto': 'Enter the current Insectary ID and the correct one',
  'El ID nuevo es igual al actual': 'The new ID is the same as the current one',
  // server/premade.mjs
  'No quedan filas con fórmulas al final de Insectary_data: pide a PAS que añada filas':
    'No rows with formulas are left at the end of Insectary_data: ask PAS to add rows',
  'Insectary_data no tiene Insectary IDs que continuar': 'Insectary_data has no Insectary IDs to continue',
  'La columna Insectary_ID está protegida para la cuenta de la app: pide a PAS que escriba los IDs':
    'The Insectary_ID column is protected for the app’s account: ask PAS to write the IDs',
  // server/knowledge.mjs, server/t3admin.mjs
  'No se pudo iniciar la sincronización con Drive': 'The sync with Drive could not be started',
  'No se pudo iniciar la actualización de T3': 'The T3 update could not be started',
  'Elige una versión de T3': 'Choose a T3 version',
  'Ya se está actualizando T3': 'T3 is already being updated',
  'Esa versión de T3 no está publicada ni guardada en este servidor': 'That T3 version is neither released nor kept on this server',
  // server/census.mjs
  'Ese censo no existe': 'That census does not exist',
  'Ese censo ya terminó': 'That census has already finished',
  'Ese censo no está terminado': 'That census is not finished',
  'Elige la especie del censo': 'Choose the census species',
  'Fecha no válida': 'Invalid date',
  'Marca no válida': 'Invalid mark',
  'Duda no válida': 'Invalid doubt',
  'Escribe el ID que se leyó': 'Type the ID that was read',
  'Esa mariposa no está en Insectary_data': 'That butterfly is not in Insectary_data',
  'Esa marca ya no está': 'That mark is no longer there',
  'El censo cambió mientras lo revisabas: revísalo otra vez': 'The census changed while you were reviewing it: review it again',
  'Las desapariciones ya están en Google Sheets: corrígelas en Muertes o deshazlas en Historial':
    'The disappearances are already in Google Sheets: correct them in Deaths or undo them in History',
  // A tab of the other version, Stable or Lab (server/index.mjs CHANNEL_CHANGED; App.vue's banner too).
  'Esta página es de la otra versión de la app (Stable o Lab). Recárgala antes de guardar.':
    'This page belongs to the other version of the app (Stable or Lab). Reload it before saving.',
} as Record<string, string>
