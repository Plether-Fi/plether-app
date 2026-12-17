import { useSettingsStore } from '../../stores/settingsStore'
import { PERPS_RELEASE_IS_DEPLOYED, PERPS_SETTLEMENT_TOKEN_LABEL } from '../../contracts/perpsAddresses'

export function SepoliaNoticeBar() {
  const openSepoliaWelcome = useSettingsStore((s) => s.openSepoliaWelcome)

  if (!PERPS_RELEASE_IS_DEPLOYED) {
    return <div role="status" className="bg-brand-yellow page-gutter py-3 text-center text-sm text-[#250917]">{PERPS_SETTLEMENT_TOKEN_LABEL} perps are being prepared. Testnet funding will open after deployment.</div>
  }

  return (
    <div className="flex min-h-11 flex-col items-stretch justify-center gap-1 bg-brand-yellow page-gutter py-1.5 text-center text-xs font-medium leading-normal text-[#250917] sm:flex-row sm:items-center sm:gap-3 sm:py-2.5 sm:text-sm">
      <span>
        <span className="block sm:inline">You’re on the Arbitrum Sepolia testnet.</span>{' '}
        <strong className="font-bold">Mainnet is live.</strong>{' '}
        <a
          href="https://app.plether.com"
          target="_blank"
          rel="noopener noreferrer"
          className="inline-block font-bold underline underline-offset-4"
        >
          Trade with real USDG on Arbitrum One <span aria-hidden="true">↗</span>
        </a>
      </span>
      <button
        type="button"
        onClick={openSepoliaWelcome}
        className="group min-h-11 shrink-0 border border-[#250917] px-3 py-1 text-xs font-semibold text-[#250917] transition-[color,background-color,border-color] duration-[240ms] ease-[cubic-bezier(0.22,1,0.36,1)] hover:bg-[#250917] hover:text-white motion-reduce:transition-none"
      >
        <span className="button-underline-label">Get test {PERPS_SETTLEMENT_TOKEN_LABEL}</span>
      </button>
    </div>
  )
}
