import { useQuery, useQueryClient } from '@tanstack/react-query'
import { useEffect, useState } from 'react'
import type { Address, Hex } from 'viem'
import { PERPS_LIFECYCLE_STATUS } from '../contracts/perpsOrderV3'
import { usePerpsHistory } from '../hooks/usePerpsHistory'
import { usePerpsTrading } from '../hooks/usePerpsTrading'
import { getInsightsPositionUrl, getInsightsTxUrl } from '../utils/insights'
import { Button, InsightsLinkButton, TransactionHashLink } from './ui'

type OrderOutcomeTone = 'executed' | 'failed' | 'pending'
type LiveOutcome = 'Executed' | 'Failed' | null

function resolveOrderTone(
  liveOutcome: LiveOutcome | undefined,
  orderStatus: string | undefined,
): OrderOutcomeTone {
  if (liveOutcome === 'Executed' || orderStatus === 'Executed') return 'executed'
  if (
    liveOutcome === 'Failed' ||
    (orderStatus !== undefined && orderStatus !== 'Committed' && orderStatus !== 'Executed')
  ) {
    return 'failed'
  }
  return 'pending'
}

/** Submission confirmation never stands in for trade execution. */
export function RecoveredOrderStatus(props: {
  accountAddress: Address
  transactionHash: Hex
  clientOrderId?: Hex | undefined
  liveOrderId?: bigint | undefined
}) {
  const history = usePerpsHistory()
  const account = props.accountAddress.toLowerCase()
  const clientOrderId = props.clientOrderId?.toLowerCase()
  const transactionHash = props.transactionHash.toLowerCase()
  const matches = history.orderHistory.filter(
    order =>
      order.account.toLowerCase() === account &&
      (clientOrderId !== undefined
        ? order.clientOrderId.toLowerCase() === clientOrderId
        : order.commitTxHash?.toLowerCase() === transactionHash),
  )
  const order = matches.length === 1 ? matches[0] : undefined
  const liveOrderId = props.liveOrderId
  const showLiveOutcome =
    liveOrderId !== undefined &&
    clientOrderId !== undefined &&
    (!order || order.status === 'Committed')
  const [liveOutcome, setLiveOutcome] = useState<LiveOutcome>(null)

  const tone = resolveOrderTone(showLiveOutcome ? liveOutcome : undefined, order?.status)
  const toneClasses =
    tone === 'executed'
      ? 'border-positive/35 bg-positive/10'
      : tone === 'failed'
        ? 'border-brand-orange/40 bg-brand-orange/10'
        : 'border-brand-peach/30 bg-brand-peach/5'
  const dotClass =
    tone === 'executed'
      ? 'bg-positive'
      : tone === 'failed'
        ? 'bg-brand-orange'
        : 'bg-brand-peach'

  const resolvedOrderId = order?.orderId ?? liveOrderId
  const showPositionLink = tone === 'executed' && resolvedOrderId !== undefined
  const revealTxHash = order?.revealTxHash
  const showRefreshButton = tone === 'pending' || Boolean(history.orderHistoryError)

  return (
    <div className={`space-y-2.5 border p-3 text-xs ${toneClasses}`}>
      <div className="flex flex-wrap items-center justify-between gap-2">
        <p className="inline-flex items-center gap-2 font-semibold text-content-primary">
          <span className={`h-1.5 w-1.5 shrink-0 rounded-full ${dotClass}`} aria-hidden="true" />
          <span>Order submitted</span>
        </p>
        {(showPositionLink || revealTxHash) ? (
          <div className="flex flex-wrap items-center gap-1.5">
            {showPositionLink ? (
              <InsightsLinkButton
                href={getInsightsPositionUrl(props.accountAddress, resolvedOrderId.toString())}
                size="xs"
                ariaLabel="Inspect position on Plether Insights"
              >
                Position on Insights
              </InsightsLinkButton>
            ) : null}
            {revealTxHash ? (
              <span className="inline-flex items-center gap-1.5 text-content-secondary">
                <span>Reveal tx</span>
                <TransactionHashLink
                  hash={revealTxHash}
                  href={getInsightsTxUrl(revealTxHash)}
                  size="xs"
                  tone="secondary"
                  ariaLabel="Open reveal transaction on Plether Insights"
                />
              </span>
            ) : null}
          </div>
        ) : null}
      </div>

      {showLiveOutcome ? (
        <LiveOrderOutcome
          orderId={liveOrderId}
          account={account}
          clientOrderId={clientOrderId}
          onOutcome={setLiveOutcome}
        />
      ) : order ? (
        <div className="space-y-1 text-content-secondary">
          <p>
            Execution status:{' '}
            <strong className="text-content-primary">
              {order.status === 'Committed' ? 'Awaiting execution' : order.status}
            </strong>
          </p>
          <p className="font-mono text-[11px] tabular-nums text-content-secondary">
            Order #{order.orderId.toString()} · {order.side} · {order.size}
          </p>
          {history.orderHistoryError && (
            <p className="text-warning">
              The latest update is unavailable. Showing the last known status.
            </p>
          )}
        </div>
      ) : (
        <p className="leading-5 text-content-secondary">
          {history.isOrderHistoryLoading
            ? 'Loading execution status…'
            : 'Execution status is not available yet. The order was submitted; this does not confirm that the trade executed.'}
        </p>
      )}

      {showRefreshButton ? (
        <div>
          <Button
            type="button"
            variant="secondary"
            size="sm"
            onClick={() => {
              void history.refetch()
            }}
          >
            Refresh order status
          </Button>
        </div>
      ) : null}
    </div>
  )
}

function LiveOrderOutcome({
  orderId,
  account,
  clientOrderId,
  onOutcome,
}: {
  orderId: bigint
  account: string
  clientOrderId: string
  onOutcome: (outcome: LiveOutcome) => void
}) {
  const { readOrderLifecycleOutcome } = usePerpsTrading()
  const queryClient = useQueryClient()
  const queryKey = ['perps', 'live-order-outcome', account, clientOrderId, orderId.toString()] as const
  const { data } = useQuery({
    queryKey,
    queryFn: async () => {
      const previous = queryClient.getQueryData<LiveOutcome>(queryKey) ?? null
      const outcome = await readOrderLifecycleOutcome(orderId)
      if (
        outcome?.account.toLowerCase() !== account ||
        outcome.clientOrderId.toLowerCase() !== clientOrderId
      ) {
        return previous
      }
      return outcome.status === PERPS_LIFECYCLE_STATUS.EXECUTED ? 'Executed' : 'Failed'
    },
    refetchInterval: query => (query.state.data ? false : 2_000),
    retry: false,
  })

  useEffect(() => {
    onOutcome(data ?? null)
  }, [data, onOutcome])

  return (
    <p className="font-mono tabular-nums text-content-secondary">
      Order #{orderId.toString()} ·{' '}
      <strong className="text-content-primary">{data ?? 'Awaiting execution'}</strong>
    </p>
  )
}
