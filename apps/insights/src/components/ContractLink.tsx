import type { ReactNode } from 'react'
import { Link, useInRouterContext } from 'react-router-dom'

export function ContractLink({
  contractId,
  tab,
  children,
  className = 'font-mono text-brand-peach hover:underline',
  title,
}: {
  contractId: string
  tab?: 'overview' | 'read' | 'write' | 'logs' | 'events' | 'abi'
  children: ReactNode
  className?: string
  title?: string
}) {
  const inRouter = useInRouterContext()
  const base = `/protocol/contracts/${encodeURIComponent(contractId)}`
  const to = tab && tab !== 'overview' ? `${base}?tab=${tab}` : base

  if (inRouter) {
    return (
      <Link to={to} className={className} title={title}>
        {children}
      </Link>
    )
  }

  return (
    <a href={to} className={className} title={title}>
      {children}
    </a>
  )
}
