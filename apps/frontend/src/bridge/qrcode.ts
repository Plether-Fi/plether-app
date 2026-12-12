/**
 * Minimal, zero-dependency ISO/IEC 18004 QR Code encoder (Versions 1-6, ECC Level M, Byte mode).
 * Supports payloads up to 106 UTF-8 bytes — covering EVM (42 chars), Solana (32-44 chars),
 * and Tron (34 chars) deposit addresses with crisp SVG rendering and no external dependencies.
 */

export interface QrMatrix {
  readonly version: number
  readonly size: number
  readonly modules: readonly (readonly boolean[])[]
}

interface VersionSpec {
  readonly version: number
  readonly size: number
  readonly blocks: number
  readonly dataPerBlock: number
  readonly ecPerBlock: number
  readonly alignmentCenters: readonly number[]
}

// ISO/IEC 18004 Table 9 — ECC Level M (Versions 1-6, single block group each).
const VERSION_SPECS: readonly VersionSpec[] = [
  { version: 1, size: 21, blocks: 1, dataPerBlock: 16, ecPerBlock: 10, alignmentCenters: [] },
  { version: 2, size: 25, blocks: 1, dataPerBlock: 28, ecPerBlock: 16, alignmentCenters: [6, 18] },
  { version: 3, size: 29, blocks: 1, dataPerBlock: 44, ecPerBlock: 26, alignmentCenters: [6, 22] },
  { version: 4, size: 33, blocks: 2, dataPerBlock: 32, ecPerBlock: 18, alignmentCenters: [6, 26] },
  { version: 5, size: 37, blocks: 2, dataPerBlock: 43, ecPerBlock: 24, alignmentCenters: [6, 30] },
  { version: 6, size: 41, blocks: 4, dataPerBlock: 27, ecPerBlock: 16, alignmentCenters: [6, 34] },
]

// Precomputed GF(256) exp/log tables for primitive polynomial x^8 + x^4 + x^3 + x^2 + 1 (0x11d).
const GF_EXP = new Uint8Array(512)
const GF_LOG = new Uint8Array(256)
{
  let x = 1
  for (let i = 0; i < 255; i += 1) {
    GF_EXP[i] = x
    GF_LOG[x] = i
    x <<= 1
    if ((x & 0x100) !== 0) x ^= 0x11d
  }
  for (let i = 255; i < 512; i += 1) {
    GF_EXP[i] = GF_EXP[i - 255]
  }
}

function gfMul(a: number, b: number): number {
  if (a === 0 || b === 0) return 0
  return GF_EXP[GF_LOG[a] + GF_LOG[b]]
}

function rsGeneratorPoly(degree: number): Uint8Array {
  let poly = new Uint8Array([1])
  for (let i = 0; i < degree; i += 1) {
    const next = new Uint8Array(poly.length + 1)
    const root = GF_EXP[i]
    for (let j = 0; j < poly.length; j += 1) {
      next[j] ^= poly[j]
      next[j + 1] ^= gfMul(poly[j], root)
    }
    poly = next
  }
  return poly
}

function rsComputeEcc(data: Uint8Array, ecCount: number): Uint8Array {
  const gen = rsGeneratorPoly(ecCount)
  const remainder = new Uint8Array(ecCount)
  for (const byte of data) {
    const factor = byte ^ remainder[0]
    remainder.copyWithin(0, 1)
    remainder[ecCount - 1] = 0
    if (factor !== 0) {
      for (let j = 0; j < ecCount; j += 1) {
        remainder[j] ^= gfMul(gen[j + 1], factor)
      }
    }
  }
  return remainder
}

function encodeDataCodewords(bytes: Uint8Array, totalDataCodewords: number): Uint8Array {
  const bits: number[] = []
  const pushBits = (value: number, count: number) => {
    for (let i = count - 1; i >= 0; i -= 1) {
      bits.push((value >>> i) & 1)
    }
  }

  // Byte mode indicator (0100) + 8-bit length (valid for Versions 1-9).
  pushBits(0b0100, 4)
  pushBits(bytes.length, 8)
  for (const b of bytes) pushBits(b, 8)

  const capacityBits = totalDataCodewords * 8
  const terminatorLen = Math.min(4, capacityBits - bits.length)
  pushBits(0, terminatorLen)
  while (bits.length % 8 !== 0) bits.push(0)

  const out = new Uint8Array(totalDataCodewords)
  const byteLen = bits.length / 8
  for (let i = 0; i < byteLen; i += 1) {
    let v = 0
    for (let b = 0; b < 8; b += 1) {
      v = (v << 1) | bits[i * 8 + b]
    }
    out[i] = v
  }

  let padIndex = 0
  for (let i = byteLen; i < totalDataCodewords; i += 1) {
    out[i] = padIndex % 2 === 0 ? 0xec : 0x11
    padIndex += 1
  }
  return out
}

function interleaveBlocks(data: Uint8Array, spec: VersionSpec): Uint8Array {
  const dataBlocks: Uint8Array[] = []
  const ecBlocks: Uint8Array[] = []
  for (let b = 0; b < spec.blocks; b += 1) {
    const start = b * spec.dataPerBlock
    const block = data.subarray(start, start + spec.dataPerBlock)
    dataBlocks.push(block)
    ecBlocks.push(rsComputeEcc(block, spec.ecPerBlock))
  }

  const totalBytes = spec.blocks * (spec.dataPerBlock + spec.ecPerBlock)
  const result = new Uint8Array(totalBytes)
  let offset = 0
  for (let i = 0; i < spec.dataPerBlock; i += 1) {
    for (let b = 0; b < spec.blocks; b += 1) {
      result[offset] = dataBlocks[b][i]
      offset += 1
    }
  }
  for (let i = 0; i < spec.ecPerBlock; i += 1) {
    for (let b = 0; b < spec.blocks; b += 1) {
      result[offset] = ecBlocks[b][i]
      offset += 1
    }
  }
  return result
}

function computeFormatBits(maskPattern: number): number {
  // ECC Level M indicator is 0b00.
  const data = maskPattern & 0x7
  let rem = data << 10
  for (let i = 14; i >= 10; i -= 1) {
    if (((rem >>> i) & 1) !== 0) {
      rem ^= 0x537 << (i - 10)
    }
  }
  return ((data << 10) | rem) ^ 0x5412
}

function maskBit(mask: number, row: number, col: number): boolean {
  switch (mask) {
    case 0: return (row + col) % 2 === 0
    case 1: return row % 2 === 0
    case 2: return col % 3 === 0
    case 3: return (row + col) % 3 === 0
    case 4: return (Math.floor(row / 2) + Math.floor(col / 3)) % 2 === 0
    case 5: return ((row * col) % 2) + ((row * col) % 3) === 0
    case 6: return (((row * col) % 2) + ((row * col) % 3)) % 2 === 0
    case 7: return (((row + col) % 2) + ((row * col) % 3)) % 2 === 0
    default: return false
  }
}

function placeFormatInfo(grid: boolean[][], size: number, mask: number): void {
  const bits = computeFormatBits(mask)
  const bitAt = (idx: number) => ((bits >>> idx) & 1) !== 0

  // Around top-left finder (bits 14 down to 0).
  for (let i = 0; i <= 5; i += 1) grid[8][i] = bitAt(14 - i)
  grid[8][7] = bitAt(8)
  grid[8][8] = bitAt(7)
  grid[7][8] = bitAt(6)
  for (let i = 0; i <= 5; i += 1) grid[5 - i][8] = bitAt(5 - i)

  // Bottom-left vertical (bits 14 down to 8) & top-right horizontal (bits 7 down to 0).
  for (let i = 0; i <= 6; i += 1) grid[size - 1 - i][8] = bitAt(14 - i)
  for (let i = 0; i <= 7; i += 1) grid[8][size - 8 + i] = bitAt(7 - i)
}

function penaltyScore(grid: boolean[][], size: number): number {
  let score = 0
  // Rule 1: 5+ consecutive same-color modules in rows/cols.
  for (let r = 0; r < size; r += 1) {
    let runColor = grid[r][0]
    let runLen = 1
    for (let c = 1; c < size; c += 1) {
      if (grid[r][c] === runColor) {
        runLen += 1
      } else {
        if (runLen >= 5) score += 3 + (runLen - 5)
        runColor = grid[r][c]
        runLen = 1
      }
    }
    if (runLen >= 5) score += 3 + (runLen - 5)
  }
  for (let c = 0; c < size; c += 1) {
    let runColor = grid[0][c]
    let runLen = 1
    for (let r = 1; r < size; r += 1) {
      if (grid[r][c] === runColor) {
        runLen += 1
      } else {
        if (runLen >= 5) score += 3 + (runLen - 5)
        runColor = grid[r][c]
        runLen = 1
      }
    }
    if (runLen >= 5) score += 3 + (runLen - 5)
  }
  // Rule 2: 2x2 same-color blocks.
  for (let r = 0; r < size - 1; r += 1) {
    for (let c = 0; c < size - 1; c += 1) {
      const v = grid[r][c]
      if (v === grid[r][c + 1] && v === grid[r + 1][c] && v === grid[r + 1][c + 1]) {
        score += 3
      }
    }
  }
  // Rule 4: dark module balance.
  let dark = 0
  for (let r = 0; r < size; r += 1) {
    for (let c = 0; c < size; c += 1) {
      if (grid[r][c]) dark += 1
    }
  }
  const pct = (dark * 100) / (size * size)
  score += Math.floor(Math.abs(pct - 50) / 5) * 10
  return score
}

export function encodeQrCode(text: string): QrMatrix {
  const bytes = new TextEncoder().encode(text)
  const spec = VERSION_SPECS.find((s) => bytes.length <= s.blocks * s.dataPerBlock - 2)
  if (!spec) {
    throw new Error('QR code payload exceeds Version 6 ECC-M capacity (106 bytes).')
  }

  const size = spec.size
  const base: boolean[][] = Array.from({ length: size }, () => Array<boolean>(size).fill(false))
  const reserved: boolean[][] = Array.from({ length: size }, () => Array<boolean>(size).fill(false))

  const setFunction = (r: number, c: number, dark: boolean) => {
    if (r < 0 || c < 0 || r >= size || c >= size) return
    base[r][c] = dark
    reserved[r][c] = true
  }

  // Finder patterns + 1-module separators.
  const placeFinder = (top: number, left: number) => {
    for (let dr = -1; dr <= 7; dr += 1) {
      for (let dc = -1; dc <= 7; dc += 1) {
        const inOuter = dr >= 0 && dr <= 6 && dc >= 0 && dc <= 6
        const isBorder = dr === 0 || dr === 6 || dc === 0 || dc === 6
        const isCore = dr >= 2 && dr <= 4 && dc >= 2 && dc <= 4
        setFunction(top + dr, left + dc, inOuter && (isBorder || isCore))
      }
    }
  }
  placeFinder(0, 0)
  placeFinder(0, size - 7)
  placeFinder(size - 7, 0)

  // Timing patterns.
  for (let i = 8; i < size - 8; i += 1) {
    setFunction(6, i, i % 2 === 0)
    setFunction(i, 6, i % 2 === 0)
  }

  // Alignment patterns (skip corners overlapping finders).
  for (const rCenter of spec.alignmentCenters) {
    for (const cCenter of spec.alignmentCenters) {
      if (
        (rCenter <= 8 && cCenter <= 8) ||
        (rCenter <= 8 && cCenter >= size - 9) ||
        (rCenter >= size - 9 && cCenter <= 8)
      ) {
        continue
      }
      for (let dr = -2; dr <= 2; dr += 1) {
        for (let dc = -2; dc <= 2; dc += 1) {
          const dist = Math.max(Math.abs(dr), Math.abs(dc))
          setFunction(rCenter + dr, cCenter + dc, dist !== 1)
        }
      }
    }
  }

  // Reserve format info strips + mandatory dark module.
  for (let i = 0; i <= 8; i += 1) {
    if (!reserved[8][i]) setFunction(8, i, false)
    if (!reserved[i][8]) setFunction(i, 8, false)
  }
  for (let i = 0; i < 8; i += 1) {
    setFunction(8, size - 1 - i, false)
    if (i < 7) setFunction(size - 1 - i, 8, false)
  }
  setFunction(4 * spec.version + 9, 8, true)

  // Encode & interleave data + Reed-Solomon ECC codewords.
  const codewords = interleaveBlocks(
    encodeDataCodewords(bytes, spec.blocks * spec.dataPerBlock),
    spec,
  )

  // Place data bits in standard bottom-right zigzag columns.
  let bitIndex = 0
  const totalBits = codewords.length * 8
  let upward = true
  for (let rightCol = size - 1; rightCol >= 1; rightCol -= 2) {
    if (rightCol === 6) rightCol -= 1
    for (let step = 0; step < size; step += 1) {
      const row = upward ? size - 1 - step : step
      for (let dx = 0; dx < 2; dx += 1) {
        const col = rightCol - dx
        if (reserved[row][col]) continue
        let dark = false
        if (bitIndex < totalBits) {
          const byte = codewords[bitIndex >>> 3]
          dark = ((byte >>> (7 - (bitIndex & 7))) & 1) !== 0
          bitIndex += 1
        }
        base[row][col] = dark
      }
    }
    upward = !upward
  }

  // Evaluate all 8 standard masks and pick the lowest-penalty pattern.
  let bestGrid = base
  let bestScore = Number.POSITIVE_INFINITY
  for (let mask = 0; mask < 8; mask += 1) {
    const candidate = base.map((row, r) =>
      row.map((val, c) => (reserved[r][c] ? val : maskBit(mask, r, c) ? !val : val)),
    )
    placeFormatInfo(candidate, size, mask)
    const score = penaltyScore(candidate, size)
    if (score < bestScore) {
      bestScore = score
      bestGrid = candidate
    }
  }

  return {
    version: spec.version,
    size,
    modules: bestGrid,
  }
}
