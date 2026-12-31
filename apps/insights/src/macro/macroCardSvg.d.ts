import type { Messages } from '../i18n/macro'
import type { ShareCardStyle } from '../share/style'
import type { MacroMatrixCardPayload, MacroRecapCardPayload } from './viewModel.ts'

export declare const MACRO_CARD_WIDTH: number
export declare const MACRO_CARD_HEIGHT: number
export declare function escapeXml(value: unknown): string
export declare function macroCardText(data: MacroMatrixCardPayload | MacroRecapCardPayload, i18n?: Messages): string
export declare function macroCardReturnText(value: number, i18n?: Messages): string
export declare function buildMacroMatrixCardSvg(
  data: MacroMatrixCardPayload,
  embeddedStyle?: string,
  style?: ShareCardStyle,
  i18n?: Messages,
): string
export declare function buildMacroRecapCardSvg(
  data: MacroRecapCardPayload,
  embeddedStyle?: string,
  style?: ShareCardStyle,
  i18n?: Messages,
): string
export declare function buildMacroOgScheduleSvg(options: {
  title: string
  subtitle: string
  effectiveAt: string | null
  evidenceLabel?: string
  canonicalUrl?: string
  networkName?: string
}, style?: ShareCardStyle): string
