/** Send stereo settings to a plugin. */
function balance({ left, right }: { left: number, right: number }): number {
  return left - right
}

const spread = balance({ right: 0.8, left: 0.2 })
const center = 0.5
