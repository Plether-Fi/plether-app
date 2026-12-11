export interface BridgeNetworkIconProps {
  chainId: number
  size?: number
  className?: string
}

export function BridgeNetworkIcon({
  chainId,
  size = 20,
  className = '',
}: BridgeNetworkIconProps) {
  const shared = {
    width: size,
    height: size,
    viewBox: '0 0 24 24',
    fill: 'none',
    'aria-hidden': true as const,
    className: `shrink-0 ${className}`.trim(),
  }

  switch (chainId) {
    case 42161: // Arbitrum One
      return (
        <svg {...shared}>
          <circle cx="12" cy="12" r="11" fill="#213147" stroke="#28A0F0" strokeWidth="1.5" />
          <path d="M12.2 6.2L7.3 15.6H9.8L12.7 10L14.2 12.9L12.6 15.9L14.2 17.5L17.4 11.4L14.4 6.2H12.2Z" fill="#FFFFFF" />
          <path d="M14.8 11.7L13.1 15L14.7 17.6L17.5 15.8L14.8 11.7Z" fill="#28A0F0" />
          <path d="M11.6 13.8L10.3 16.3L11.7 17.6L13 15.1L11.6 13.8Z" fill="#96BEDC" />
        </svg>
      )
    case 1: // Ethereum
      return (
        <svg {...shared}>
          <circle cx="12" cy="12" r="11" fill="#627EEA" />
          <path d="M12 4.8L7.6 12.1L12 14.7L16.4 12.1L12 4.8Z" fill="#FFFFFF" fillOpacity="0.92" />
          <path d="M12 4.8V14.7L16.4 12.1L12 4.8Z" fill="#FFFFFF" fillOpacity="0.65" />
          <path d="M12 15.7L7.6 13.1L12 19.2L16.4 13.1L12 15.7Z" fill="#FFFFFF" fillOpacity="0.92" />
          <path d="M12 15.7V19.2L16.4 13.1L12 15.7Z" fill="#FFFFFF" fillOpacity="0.65" />
        </svg>
      )
    case 8453: // Base
      return (
        <svg {...shared}>
          <circle cx="12" cy="12" r="11" fill="#0052FF" />
          <path
            d="M12.1 17.5C15.15 17.5 17.6 15.05 17.6 12C17.6 8.95 15.15 6.5 12.1 6.5C9.22 6.5 6.86 8.7 6.62 11.52H13.4V12.48H6.62C6.86 15.3 9.22 17.5 12.1 17.5Z"
            fill="#FFFFFF"
          />
        </svg>
      )
    case 10: // OP Mainnet
      return (
        <svg {...shared}>
          <circle cx="12" cy="12" r="11" fill="#FF0420" />
          <path
            d="M8.7 15.2C6.95 15.2 5.9 14.05 6.15 12.15C6.4 10.25 7.7 8.9 9.55 8.9C11.3 8.9 12.35 10.05 12.1 11.95C11.85 13.85 10.55 15.2 8.7 15.2ZM8.95 13.55C9.75 13.55 10.25 12.9 10.4 11.95C10.52 11.05 10.15 10.55 9.35 10.55C8.55 10.55 8.05 11.2 7.9 12.15C7.78 13.05 8.15 13.55 8.95 13.55Z"
            fill="#FFFFFF"
          />
          <path
            d="M12.65 15L13.5 9.05H16.15C17.5 9.05 18.25 9.8 18.08 11.05C17.9 12.35 16.95 13.15 15.55 13.15H14.55L14.3 15H12.65ZM14.8 11.7H15.5C16.05 11.7 16.38 11.42 16.45 11C16.52 10.6 16.25 10.42 15.72 10.42H14.98L14.8 11.7Z"
            fill="#FFFFFF"
          />
        </svg>
      )
    case 137: // Polygon
      return (
        <svg {...shared}>
          <circle cx="12" cy="12" r="11" fill="#8247E5" />
          <path
            d="M15.6 9.3C15.2 9.08 14.72 9.08 14.32 9.3L12.2 10.52L10.75 11.36L8.65 12.56C8.25 12.78 7.77 12.78 7.37 12.56L5.72 11.6C5.32 11.38 5.08 10.95 5.08 10.5V8.62C5.08 8.17 5.32 7.75 5.72 7.52L7.35 6.58C7.75 6.36 8.23 6.36 8.63 6.58L10.26 7.52C10.66 7.75 10.9 8.17 10.9 8.62V9.84L12.2 9.08V7.85C12.2 7.4 11.96 6.98 11.56 6.75L8.65 5.07C8.25 4.85 7.77 4.85 7.37 5.07L4.44 6.75C4.04 6.98 3.8 7.4 3.8 7.85V11.24C3.8 11.69 4.04 12.11 4.44 12.34L7.37 14.02C7.77 14.24 8.25 14.24 8.65 14.02L10.75 12.82L12.2 11.98L14.3 10.78C14.7 10.56 15.18 10.56 15.58 10.78L17.21 11.72C17.61 11.94 17.85 12.37 17.85 12.82V14.7C17.85 15.15 17.61 15.57 17.21 15.8L15.6 16.74C15.2 16.96 14.72 16.96 14.32 16.74L12.69 15.8C12.29 15.57 12.05 15.15 12.05 14.7V13.48L10.75 14.24V15.47C10.75 15.92 10.99 16.34 11.39 16.57L14.32 18.25C14.72 18.47 15.2 18.47 15.6 18.25L18.51 16.57C18.91 16.34 19.15 15.92 19.15 15.47V12.08C19.15 11.63 18.91 11.21 18.51 10.98L15.6 9.3Z"
            fill="#FFFFFF"
            transform="scale(0.86) translate(2 2)"
          />
        </svg>
      )
    case 56: // BNB Smart Chain
      return (
        <svg {...shared}>
          <circle cx="12" cy="12" r="11" fill="#F0B90B" />
          <path d="M9.1 10.8L12 7.9L14.9 10.8L16.6 9.1L12 4.5L7.4 9.1L9.1 10.8Z" fill="#FFFFFF" />
          <path d="M4.5 12L6.2 10.3L7.9 12L6.2 13.7L4.5 12Z" fill="#FFFFFF" />
          <path d="M9.1 13.2L12 16.1L14.9 13.2L16.6 14.9L12 19.5L7.4 14.9L9.1 13.2Z" fill="#FFFFFF" />
          <path d="M16.1 12L17.8 10.3L19.5 12L17.8 13.7L16.1 12Z" fill="#FFFFFF" />
          <path d="M13.75 12L12 10.25L10.25 12L12 13.75L13.75 12Z" fill="#FFFFFF" />
        </svg>
      )
    case 43114: // Avalanche
      return (
        <svg {...shared}>
          <circle cx="12" cy="12" r="11" fill="#E84142" />
          <path d="M11.35 6.45C11.64 5.95 12.36 5.95 12.65 6.45L14.15 9.05C14.3 9.3 14.3 9.62 14.15 9.88L10.45 16.3C10.16 16.8 9.62 17.1 9.04 17.1H6.6C6.02 17.1 5.66 16.47 5.95 15.97L11.35 6.45Z" fill="#FFFFFF" />
          <path d="M14.78 12.2C15.07 11.7 15.79 11.7 16.08 12.2L17.92 15.4C18.21 15.9 17.85 16.53 17.27 16.53H13.6C13.02 16.53 12.66 15.9 12.95 15.4L14.78 12.2Z" fill="#FFFFFF" />
        </svg>
      )
    case 57073: // Ink
      return (
        <svg {...shared}>
          <circle cx="12" cy="12" r="11" fill="#7132F5" />
          <path d="M12 5.4C12 5.4 7.4 10.45 7.4 13.65C7.4 16.2 9.46 18.25 12 18.25C14.54 18.25 16.6 16.2 16.6 13.65C16.6 10.45 12 5.4 12 5.4Z" fill="#FFFFFF" />
          <circle cx="10.6" cy="13.8" r="1.15" fill="#7132F5" />
        </svg>
      )
    case 59144: // Linea
      return (
        <svg {...shared}>
          <circle cx="12" cy="12" r="11" fill="#121212" stroke="#61DFFF" strokeWidth="1.5" />
          <path d="M7.8 7.5H10V15H16.2V17H7.8V7.5Z" fill="#FFFFFF" />
          <circle cx="15.3" cy="8.7" r="1.7" fill="#61DFFF" />
        </svg>
      )
    case 792703809: // Solana
      return (
        <svg {...shared}>
          <circle cx="12" cy="12" r="11" fill="#14141F" stroke="#14F195" strokeWidth="1.4" />
          <path d="M7.2 8.7L8.6 7.2H16.9L15.5 8.7H7.2Z" fill="#9945FF" />
          <path d="M7.2 12.75L8.6 11.25H16.9L15.5 12.75H7.2Z" fill="#2BC4C4" />
          <path d="M7.2 16.8L8.6 15.3H16.9L15.5 16.8H7.2Z" fill="#14F195" />
        </svg>
      )
    case 728126428: // Tron
      return (
        <svg {...shared}>
          <circle cx="12" cy="12" r="11" fill="#EB0029" />
          <path
            d="M6.4 7.4L17.4 9.2L11.7 18.1L6.4 7.4ZM8.6 8.8L11.7 15.1L14.5 10.6L8.6 8.8ZM12.8 10.7L15.7 10.1L12.7 14.9L12.8 10.7Z"
            fill="#FFFFFF"
          />
        </svg>
      )
    default:
      return (
        <svg {...shared}>
          <circle cx="12" cy="12" r="11" fill="#3B212D" stroke="#FFAB96" strokeWidth="1.5" />
          <circle cx="12" cy="12" r="4" fill="#FFAB96" />
        </svg>
      )
  }
}
