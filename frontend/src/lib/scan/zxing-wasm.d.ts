declare module '@zxing-wasm/reader' {
  export interface ZXingReaderOptions {
    formats?: string[]
    binarizer?: 'LocalAverage' | 'GlobalHistogram' | 'FixedThreshold' | 'BoolCast'
    tryHarder?: boolean
    tryRotate?: boolean
    tryInvert?: boolean
    tryDownscale?: boolean
    maxNumberOfSymbols?: number
    minLineCount?: number
  }

  export interface ZXingPoint {
    x: number
    y: number
  }

  export interface ZXingReadResult {
    isValid: boolean
    text: string
    format: string
    isMirrored?: boolean
    position?: {
      topLeft: ZXingPoint
      topRight: ZXingPoint
      bottomLeft: ZXingPoint
      bottomRight: ZXingPoint
    }
  }

  export interface ZXingImageData {
    width: number
    height: number
    data: Uint8ClampedArray
  }

  export function prepareZXingModule(options?: {
    overrides?: { wasmBinary?: ArrayBuffer | Uint8Array; locateFile?: (path: string, prefix: string) => string }
    fireImmediately?: boolean
  }): Promise<unknown>

  export function readBarcodes(input: ZXingImageData, options?: ZXingReaderOptions): Promise<ZXingReadResult[]>
}

declare module '@zxing-wasm/wasm?url' {
  const wasmUrl: string
  export default wasmUrl
}
