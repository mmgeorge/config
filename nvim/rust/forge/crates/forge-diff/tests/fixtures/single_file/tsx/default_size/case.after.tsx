type IconProps = { size?: number; label: string }

export function Icon({ size = 24, label }: IconProps) {
  return (
    <svg width={size} height={size} viewBox="0 0 16 16">
      <title>{label}</title>
      <circle cx="8" cy="8" r="7" />
    </svg>
  )
}
