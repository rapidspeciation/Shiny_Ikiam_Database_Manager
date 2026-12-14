# Guía del Asistente para el equipo Ithomiini

Guía corta para usar el Asistente de la app (pestaña «Asistente» en ithomiini-ikiam.com). Está escrita para el equipo; los detalles técnicos están en `docs/assistant-tools-rack-reader.md` y en `assistant/AGENTS.md`.

## 1. Depósito en el ultracongelador del LBI

Los tubos de tejido se guardan en racks de 96 tubos (A1 a H12) en el ultracongelador de -80 °C del Laboratorio de Biología Integrativa (LBI). Para cada depósito el LBI pide una hoja Excel con la ubicación de cada tubo (el «Anexo1»: una hoja por rack). El Asistente arma esa hoja a partir de fotos del fondo del rack, sin tener que escanear tubo por tubo.

### Pasos del depósito (protocolo de Alex P. Arias-Cruz)

Todo se hace en horario laboral del LBI, de lunes a viernes (no fines de semana ni feriados).

1. **Pedir espacio con 48 horas de anticipación.** Escribir un correo al Director del LBI pidiendo espacio en el ultracongelador. Solo se deposita después de recibir la autorización.
2. **Coordinar la entrega** con el técnico del LBI (fecha y hora).
3. **Rotular la caja** con: nombre del proyecto, persona responsable de la entrega, docente responsable del proyecto, fecha de entrega y nombre del técnico del LBI que recibe (este último se llena al entregar).
4. **Llenar el formulario** «Depósito de Material Biológico Biobanco IKIAM (Temporal)»: https://forms.gle/ngvEwZxNUzhTg5NN6
5. **Enviar la documentación.** Después del depósito, enviar un correo al Director del LBI con:
   - el Excel con la ubicación de las muestras en el ultracongelador (el Anexo1 que prepara el Asistente, ver abajo);
   - la solicitud de depósito temporal de tejidos.

   Los formatos están en el Drive de Ithomiini. Sin la documentación completa no se aceptan las muestras.

**Retiro de muestras:** avisar por correo al Director del LBI la fecha del retiro con 48 horas de anticipación. Después del retiro, escribirle cuántas cajas o tubos se retiraron. Si se retira solo una parte, adjuntar el Excel actualizado con lo que queda en el ultracongelador.

La dirección de correo del Director del LBI está en el protocolo de Alex, en el Drive del proyecto.

### Fotos del rack

1. Voltea el rack y apóyalo con los fondos de los tubos hacia arriba.
2. Toma **unas 3 fotos desde unos 40 a 50 cm**, con el **zoom 2x**, para que el rack llene casi toda la foto y todos los tubos salgan enfocados (de muy cerca el teléfono solo enfoca el centro).
3. Que se vea el **código del rack** (el cuadrado impreso en una esquina).
4. Entre una foto y otra, **cambia un poco el ángulo (unos 10 a 15°, no más)**, para que el brillo caiga en tubos distintos.
5. **Sin flash** y evitando la luz directa del techo sobre el rack.
6. Envía las **fotos originales**, no capturas de pantalla.

### En el chat del Asistente

1. Adjunta las fotos (de 1 a 6 fotos del mismo rack) y pide, por ejemplo: «lee este rack y prepara el Anexo1».
2. El Asistente dice cuántos tubos leyó y cuáles faltan. Para un tubo que falta puedes:
   - mandar otra foto desde otro ángulo (envía de nuevo todas las fotos), o
   - **dictar el número de la etiqueta lateral del tubo**, o
   - decir que ese pocillo está vacío.
3. **Posición A1.** Una foto del fondo es como un espejo del rack visto desde arriba, así que A1 puede estar en una de dos esquinas. Muchas veces los números de los tubos lo resuelven solos. Si no, el Asistente pregunta qué tubo está en A1 (mirando el rack desde arriba, donde está impreso A1) o si el código del rack está junto a A12 o a H12. Si el tubo de A1 no se leyó en las fotos (por un reflejo, por ejemplo), te pide el número del tubo en A12 o en H1: cualquier tubo de esquina que sí se leyó ubica el rack. Nunca adivina A1, porque el Excel va al LBI con las posiciones.
4. Te pedirá lo que falte para la hoja: responsable, estantería, fila del rack y caja (el ultracongelador es LBI062 si no dices otro).
5. Te da un enlace para descargar el Excel. Revísalo antes de enviarlo al LBI.
6. También busca los tubos en la base: dice cuántos tienen su fila (CAM, especie, sexo, tejido) y cuáles todavía no están registrados.

Estas herramientas no cambian la base de datos ni el Drive. Por ahora solo racks de 96 tubos (8x12); todavía no lee videos ni guarda el Excel en Drive.

## 2. Qué puede hacer el Asistente hoy

- **Digitalizar cuadernos y sobres**: fotos de páginas del insectario (clutches, emergidos, muertes, CRISPR), sobres y etiquetas pasan a filas de la hoja.
- **Monitoreo**: recorridos de Wikiloc y capturas en los transectos de Ikiam, marcas y recapturas.
- **Fotos de alas**: nombres de archivos, ordenar las carpetas de Drive, actualizar Photo_links, la Wings Gallery y los mapas, fotos que faltan.
- **Revisión de datos**: trabajar las inconsistencias y las correcciones acordadas en la pestaña «Revisión».
- **Historial**: quién cambió qué y cuándo; deshacer un guardado.
- **Racks del ultracongelador**: lo descrito arriba.
- **Cuenta de Google del proyecto**: Gmail, Calendar y archivos de Drive.
- **Guía de la app**: cómo hacer algo y dónde está, con un enlace.
- Preguntas sobre los datos (conteos, comparaciones entre hojas).

**Próximamente** (preparado, todavía no está en la app):

- **Mapas, plantas hospederas y fotos de la galería**: dónde encontrar una especie (localidades por número de registros, región y altitud), qué especies hay en un lugar, plantas hospederas con su fuente, y ejemplares con sus fotos de la Wings Gallery, con enlaces a los mapas o a la galería ya filtrados.
- **Revisión del sexo en la pestaña «Fotos»**: antes de subir un lote de fotos a Drive, comparar el sexo que da el modelo, el que dice el sobre y el de la base de datos, y marcar las diferencias para revisarlas. El modelo no se usa para *Methona confusa*, porque las etiquetas antiguas de esa especie no son confiables.

Lo que **no** hace: no escribe nada en la hoja sin que una persona lo apruebe (ver abajo), y no hace cambios grandes (mover datos de una fila a otra, vaciar o borrar muchas filas) sin preguntar antes.

## 3. Cómo se revisan los «Cambios propuestos»

Todo cambio a los datos llega primero como una propuesta. Aparece en el panel «Cambios propuestos (N)», junto al chat (debajo en el teléfono), o en su propia pestaña con el enlace de la propuesta.

1. **Lee la tabla.** Se ve como la hoja: las celdas que cambian en verde con el valor anterior tachado, las filas nuevas marcadas «nueva» y el «Motivo» de cada fila.
2. **Revisa las celdas dudosas** (ámbar, con «?»): la IA no está segura. El encabezado dice cuántas hay y la barra de la celda explica por qué y muestra otras lecturas para elegir.
3. **Corrige lo que haga falta.** Puedes escribir en la celda, o seleccionar celdas y usar «Valor de la hoja» (deja el valor actual) o «Valor de la IA». También puedes pedir la corrección en el chat.
4. **Celdas en violeta con «hoja»**: alguien editó esa celda en la hoja después de la propuesta. Elige «Mantener el de la hoja» o «Usar el de la propuesta»; «Avisar al asistente» le manda la lista.
5. **«Aplicar N filas»** escribe lo que muestra la tabla en un solo guardado. Si quedan celdas dudosas sin revisar, pregunta antes. **«Descartar»** elimina la propuesta.
6. Todo guardado se puede deshacer desde **Historial**.

Las correcciones aceptadas en la pestaña «Revisión» también llegan aquí: pide al Asistente «aplica las correcciones acordadas» o usa «Preparar propuesta aquí», y confírmalas en Cambios propuestos, bajo «Fuera de los chats del Asistente».
