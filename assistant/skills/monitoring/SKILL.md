---
name: monitoring
description: Butterfly monitoring on Ikiam transects T1–T4: Wikiloc walks (find_walk, queue_walk, get_walk) turned into Collection_data rows, hand-recorded captures, field marks (M/A/B) and recaptures, the 30-preserved rule, weather codes (paper and Wikiloc shorthand → list values), SamplingDay_data. Use when the person sends a Wikiloc link, looks up a past walk by date/place, asks about a mark or recapture, preserved vs marked, or monitoring rules.
---

# Monitoring (Ikiam transects)

The Ikiam trail (1.11 km, from section T1 by the campus to T4) is walked 4 days a
month, one walker per day, who records each butterfly as a Wikiloc waypoint
with a photo and a note (species, sex, time, height, weather, mark). The
project documentation's `monitoring.md` has the app's full rules. The walk is
always from 9:00 to 11:00. Según la base al 01/11/2026 (SamplingDay_data): one
round every month since 02/2023, 4 days (5 in 05/2026 and 10/2026), usually
every other day, starting anywhere from the 3rd to the 22nd. There is no fixed
window in the month.

## Finding a walk

Use `find_walk({ date_from, date_to, month, place, profile_id, limit, refresh })` to search indexed Wikiloc walks across all configured profiles (for example Franz's `13756119` «Franz Chandi 1» and `11910200` «Franz Chandi»). Without `refresh`, it queries SQLite instantly. When a walk from today or recent days is missing from the index (for example `last_checked` is from the previous night), call `find_walk` with `refresh: true` (checks the person's own followed profiles by default, or pass `profile_id` / `"all"`) so the server's Wikiloc importer checks Wikiloc live (~15–60 s) and updates the index — never fetch `wikiloc.com` directly (Cloudflare returns 403). If a date filter returns 0 hits after refresh, check `latest_on_refreshed_profiles` in the response for newly uploaded trails whose title had no year. If `month_candidates` or `undated > 0` appear on an older search, narrow with `place`. Only ask the person for the trail link or GPX if `refresh: true` still doesn't find it. Pass a returned `trail_url` (or `walk_id` if already imported) to `queue_walk` → `get_walk` when full waypoints or photos are needed.

## A Wikiloc walk

1. `queue_walk` → `get_walk` → one `propose_changes` with its `newRows` →
   the person confirms → `apply_proposal`.
2. In the same proposal, the walker's SamplingDay_data row for that day
   (below), or the missing values of the row the walker already typed.

The person can also import the walk in Monitoreo → Importar, which hands out
the next CAM and tube for preserved points. A GPX file uploaded there also
keeps the GPS times.

## A capture by hand (no Wikiloc)

Check a mark first (`find_records` on FieldMark_ID). Then one new
Collection_data row: the template of its fate (below) plus Collection_date,
Collection_time, Transect_section, Collector and Identifier (the walker),
SPECIES / Subspecies_Form / Sex, Rainfall, Cloud_cover,
Flight_height, and the mark (marked) or CAM and tube (preserved, only as
given).

## What goes where

- **Collection_data**, one row per capture: Purpose `Monitoring` (an
  opportunistic catch at Ikiam has Purpose `NA`), Collection_location `Ikiam`,
  Identifier = Collector = the walker, Collection_time, Flight_height (m),
  Cloud_cover per row, Rainfall per day, Transect_section 1–4.
- **Transect_section**: many rows since Apr 2026 have it blank. `get_walk`
  and the import take it from the point's GPS position, and
  `review_suggestions` (source `wikiloc-transects`) suggests the missing
  ones.
- **Which butterflies**: all Ithomiini and their tiger-pattern mimics
  (Heliconius numata and others). The 30-preserved rule applies to Ithomiini
  only.
- **SamplingDay_data**, one row per walker and day, also on days without
  captures:
  - Date, Location `Ikiam`, Purpose `Monitoring`.
  - Start_time: the start of the recording (the GPX's first time, in Ecuador
    time, UTC−5), or as the walker gives it.
  - End_time: as the walker gives it, which can be after the recording stops
    when butterflies are identified at the end (the note then says so).
    Without it, the GPX's last time, or ask.
  - Collectors_initials, several joined by `|` (`AA|FCH`).
  - Notes (rain, fallen trees, "No butterflies collected"), from the walker
    and the trail's description in Wikiloc.
- A Wikiloc GPX download has the track and its times but not the points. The
  captures come from the trail link or from screenshots of the points: each
  shows the point's time and note, and the route statistics screen gives
  «Tiempo total» and the description.

## The fates (templates)

| Fate | Release_Collect | Values |
|---|---|---|
| Preserved | `Collected_Preserved` | the field-preserved template (skill `data-rules`, field collections) with FieldMark_ID `NA` and Death_date = Preservation_date = the walk day; the weight is measured later in the lab (leave it) |
| Marked and released | `Mark_Released` | FieldMark_ID = the mark · CAM_ID, CAM_ID_insectary, Insectary_ID, Tube_1–4, Butterfly_weight, Death_date, Preservation_date, Location_Head…_wings `NA` · tube tissues and Preservation_medium `NOT_COLLECTED`, as the app's import writes them (older rows with `NA` or `NOT_PRESERVED` stay) · Preserved_dead_alive `NOT_PRESERVED` · Splitted_body `No` |
| Released unmarked | `Released_Unmarked` | as marked, with FieldMark_ID `NA`. Rare (last used Sep 2025): ask AA when it applies |

## Marks

- Written on the ventral right wing. Series: `M0`–`M99` (to Aug 2025), then
  `A1`–`A99`, then `B1`… (B73 on 26 Sep 2026). The next mark is the highest of
  the current series + 1, and after 99 the next letter starts.
- In Aug 2026 the numbering went back to B40, so B40–B59 each belong to two
  butterflies. A mark alone is not unique: use mark + species + sex.
- A mark recorded on another species is a conflict (a mistyped mark or
  species), not a recapture: ask the walker.
- In a waypoint note (`M1 Hyposcada illinissa ida hembra 9:20 0.5m NO id:
  B69`) the leading `M1` is the capture's order in the walk, not a mark.
  The mark comes after `id`. No mark → preserved. Some walkers write only the
  mark and leave the species for the photo.
- Before 2023 and on expeditions FieldMark_ID held collectors' field numbers
  (CR12, PAS16, TP5_3, LTS000009): not marks.

## Recaptures

- A recapture is a new `Mark_Released` row with the same FieldMark_ID,
  species and sex on a later date (a "Recapture" note is optional). The sheet
  has such rows since Aug 2025, and every recapture since Jul 2026 is one.
- Before that, some recaptures were written only in the marking row's note
  (2024 to May 2026: "recatch&realease transect=4…", "Recapture …"). They stay
  notes, and the app shows them in Monitoreo → Recapturas.
- A mark above the last one handed out is a new butterfly, even if the number
  was used long ago.

## The 30-preserved rule

- Once an Ithomiini species has 30 preserved individuals from
  Ikiam, Casa de Lin and Mariposario Ikiam together (every
  `Collected_Preserved` row from those places, whatever its Purpose), further
  captures there are marked and released.
- `review_issues` with show `alerts` gives the counts, the day each species
  reached 30 and those close to it.
- When you draft a preserved capture of a species already at 30, or are asked
  what to do with one, say it should be marked and released.

## Weather codes

| Written on paper / in Wikiloc | Column | Value |
|---|---|---|
| `sol`, `DS` / "Despejado" | Cloud_cover | `S_(cloudless_sunny)` |
| `parches`, `SyN` (sol y nubes) | Cloud_cover | `S&C_(sun_&_cloud_patches)` |
| `NC`, `N-C`, `N.C`, `CN` (nublado claro) | Cloud_cover | `CL_(cloudy_light)` |
| `NO`, `N-O` (nublado oscuro) | Cloud_cover | `CD_(cloudy_dark)` |
| nothing about rain, `S` (seco), `NO` in a rain column | Rainfall | `DY_(dry)` |
| `llovizna`, `LV` | Rainfall | `DZ_(drizzle)` |
| `LD` (lluvia débil), "lluvia" (inferred: say so) | Rainfall | `WR_(weak_rain)` |
| `LF` (lluvia fuerte, deduced: say so) | Rainfall | `SR_(strong_rain)` |
| `ND`, "no data" | either | `NA` |

- `NO` is overcast in a cloud column but "no rain" in a rain column.
- The 2022 paper codes were rain `LF/LD/LV/S` and cloud `NO/NC/SyN/DS`, the
  list's four values in the same order (hence `LF` = strong rain).
- A bare `C` has no known mapping: ask the walker.
- Trap envelopes use `Sol / Parches / NC` the same way.
