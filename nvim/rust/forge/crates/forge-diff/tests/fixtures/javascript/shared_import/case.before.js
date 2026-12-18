import { parse as decode } from './packet.js'

export function unpack(buffer, codec) {
  const header = decode(buffer.slice(0, 8))
  const payload = codec.decode(buffer.slice(8))
  return { header, payload }
}
