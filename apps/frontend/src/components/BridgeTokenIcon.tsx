export interface BridgeTokenIconProps {
  symbol: string
  size?: number
  className?: string
}

export function BridgeTokenIcon({
  symbol,
  size = 20,
  className = '',
}: BridgeTokenIconProps) {
  const normalized = symbol.toUpperCase()
  const shared = {
    width: size,
    height: size,
    viewBox: '0 0 24 24',
    fill: 'none',
    'aria-hidden': true as const,
    className: `shrink-0 ${className}`.trim(),
  }

  if (normalized === 'USDG') {
    return (
      <svg {...shared}>
        <circle cx="12" cy="12" r="11" fill="#0B5F47" stroke="#00FF99" strokeWidth="1.3" />
        <path
          d="M15.9 9.2C15.05 7.95 13.65 7.2 12 7.2C9.35 7.2 7.2 9.35 7.2 12C7.2 14.65 9.35 16.8 12 16.8C14.4 16.8 16.35 15.05 16.65 12.75H12.2V11.15H18.2V12.1C18.2 15.7 15.45 18.4 12 18.4C8.45 18.4 5.6 15.55 5.6 12C5.6 8.45 8.45 5.6 12 5.6C14.15 5.6 16.05 6.6 17.2 8.2L15.9 9.2Z"
          fill="#FFFFFF"
        />
      </svg>
    )
  }

  if (normalized === 'USDC' || normalized === 'USDC.E') {
    const isBridged = normalized === 'USDC.E'
    return (
      <svg {...shared}>
        <circle cx="12" cy="12" r="11" fill={isBridged ? '#1E5A9E' : '#2775CA'} stroke={isBridged ? '#7CC4FA' : 'none'} strokeWidth={isBridged ? '1.3' : '0'} />
        <path d="M8.4 7.3C6.6 8.5 5.8 10.2 5.8 12C5.8 13.8 6.6 15.5 8.4 16.7" stroke="#FFFFFF" strokeWidth="1.6" strokeLinecap="round" />
        <path d="M15.6 7.3C17.4 8.5 18.2 10.2 18.2 12C18.2 13.8 17.4 15.5 15.6 16.7" stroke="#FFFFFF" strokeWidth="1.6" strokeLinecap="round" />
        <path
          d="M12 7.2V16.8M14 9.6C14 8.7 13.1 8.2 12 8.2C10.9 8.2 10 8.7 10 9.6C10 10.5 10.7 10.9 12 11.2C13.3 11.5 14.1 12 14.1 13C14.1 14 13.2 14.6 12 14.6C10.8 14.6 9.9 14 9.9 13.1"
          stroke="#FFFFFF"
          strokeWidth="1.6"
          strokeLinecap="round"
        />
      </svg>
    )
  }

  if (normalized === 'USDT' || normalized === 'USDT0') {
    const isUsdt0 = normalized === 'USDT0'
    return (
      <svg {...shared}>
        <circle cx="12" cy="12" r="11" fill={isUsdt0 ? '#117A65' : '#26A17B'} stroke={isUsdt0 ? '#5EEAD4' : 'none'} strokeWidth={isUsdt0 ? '1.3' : '0'} />
        <path d="M7.2 7.4H16.8V9.4H13.15V16.9H10.85V9.4H7.2V7.4Z" fill="#FFFFFF" />
        <ellipse cx="12" cy="11.8" rx="5.5" ry="1.65" stroke="#FFFFFF" strokeWidth="1.35" />
      </svg>
    )
  }

  if (normalized === 'DAI') {
    return (
      <svg {...shared}>
        <circle cx="12" cy="12" r="11" fill="#F5AC37" />
        <path
          d="M7.5 7.4H11.8C14.65 7.4 16.6 9.3 16.6 12C16.6 14.7 14.65 16.6 11.8 16.6H7.5V7.4ZM9.4 9V15H11.75C13.55 15 14.65 13.8 14.65 12C14.65 10.2 13.55 9 11.75 9H9.4Z"
          fill="#FFFFFF"
        />
        <path d="M6.2 10.8H17.6M6.2 13.2H17.6" stroke="#FFFFFF" strokeWidth="1.45" strokeLinecap="round" />
      </svg>
    )
  }

  if (normalized === 'USDE') {
    return (
      <svg {...shared}>
        <circle cx="12" cy="12" r="11" fill="#18181B" stroke="#E4E4E7" strokeWidth="1.3" />
        <path d="M8 7.5H16.2L11.8 12L16.2 16.5H8L12.1 12L8 7.5Z" fill="#FFFFFF" />
      </svg>
    )
  }

  if (normalized === 'USDS') {
    return (
      <svg {...shared}>
        <circle cx="12" cy="12" r="11" fill="#F59E0B" stroke="#FDE68A" strokeWidth="1.2" />
        <path d="M12 5.4L13.55 10.45L18.6 12L13.55 13.55L12 18.6L10.45 13.55L5.4 12L10.45 10.45L12 5.4Z" fill="#FFFFFF" />
      </svg>
    )
  }

  return (
    <svg {...shared}>
      <circle cx="12" cy="12" r="11" fill="#3B212D" stroke="#FFAB96" strokeWidth="1.4" />
      <text
        x="12"
        y="15.5"
        textAnchor="middle"
        fill="#FFFFFF"
        fontSize="9"
        fontWeight="700"
        fontFamily="ui-monospace, monospace"
      >
        {normalized.slice(0, 2)}
      </text>
    </svg>
  )
}
