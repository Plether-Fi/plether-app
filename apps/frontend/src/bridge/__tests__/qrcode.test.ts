import { describe, expect, it } from 'vitest'
import { encodeQrCode } from '../qrcode'

describe('encodeQrCode (ISO/IEC 18004 ECC-M Byte mode)', () => {
  it('encodes EVM, Solana, and Tron deposit addresses into valid QR matrices with finder and timing patterns', () => {
    const cases = [
      { label: 'EVM', value: '0xA3a94f91e9073343589013950D8ceE140651F849', expectedVersion: 3, expectedSize: 29 },
      { label: 'Solana', value: '7TWyMToy7DVxiN19GAj35uj2eVu1LpxtG3auTKmoRraY', expectedVersion: 4, expectedSize: 33 },
      { label: 'Tron', value: 'TRpLooMdduhyZ1ggyyfutnVUKb8Y9iaHTv', expectedVersion: 3, expectedSize: 29 },
    ]

    for (const item of cases) {
      const qr = encodeQrCode(item.value)
      expect(qr.version).toBe(item.expectedVersion)
      expect(qr.size).toBe(item.expectedSize)
      expect(qr.modules).toHaveLength(item.expectedSize)
      expect(qr.modules.every((row) => row.length === item.expectedSize)).toBe(true)

      // Top-left finder pattern outer dark border & 3x3 dark core.
      expect(qr.modules[0][0]).toBe(true)
      expect(qr.modules[0][6]).toBe(true)
      expect(qr.modules[6][0]).toBe(true)
      expect(qr.modules[3][3]).toBe(true)
      expect(qr.modules[1][1]).toBe(false)
      // White separator outside top-left finder.
      expect(qr.modules[7][0]).toBe(false)
      expect(qr.modules[0][7]).toBe(false)
      // Timing pattern alternation on row 6 / col 6.
      expect(qr.modules[6][8]).toBe(true)
      expect(qr.modules[6][9]).toBe(false)
      expect(qr.modules[8][6]).toBe(true)
      expect(qr.modules[9][6]).toBe(false)
      // Mandatory dark module at (4*version + 9, 8).
      expect(qr.modules[4 * qr.version + 9][8]).toBe(true)
    }
  })

  it('throws cleanly if payload exceeds Version 6 ECC-M capacity', () => {
    expect(() => encodeQrCode('a'.repeat(120))).toThrow(/capacity/i)
  })
})
