// Pure shared rack math barrel (erasable TypeScript, imported by both frontend and Node 24 server).

export {
  COLS,
  CORNER_WELLS,
  FLUIDX_RACK_ID,
  RACK_ID,
  ROW_LETTERS,
  ROWS,
  TUBE_ID,
  WELLS,
  fillOrder,
  fluidxCodeWell,
  isTubeId,
  normalizeId,
  parseWell,
  photoName,
  rowFillOrder,
  sequenceFit,
  sequenceSaysTurned,
  turnedWell,
  wellOf,
} from './wells.ts'
export type { CornerWell, Mapping } from './wells.ts'

export { boxBlur, components, findSquares, flipGrayX, grayFromRgba, looksLikeDataMatrix, otsu } from './squares.ts'
export type { Component, GrayImage, Square } from './squares.ts'

export { apply, fitLattice, homography, invert, rotate } from './lattice.ts'
export type { LatticeFit, Matrix3, Point2D } from './lattice.ts'

export {
  alignFrame,
  alignReadings,
  codeOptions,
  flipMapping,
  key,
  mergeReadings,
  move,
  orient,
  placementStateOf,
  resolveOrigin,
  unkey,
} from './merge.ts'
export type {
  Alignment,
  CornerTubeInput,
  FrameAlignment,
  MergeConflict,
  MergedCell,
  MergedRack,
  MergeOptions,
  OrientationResult,
  OrientOptions,
  OriginResult,
  PlacementState,
  RackMarker,
  RackReading,
} from './merge.ts'
