import { parse as read } from './packet.js'

export function unpack(buffer, codec) {
  const header = read(buffer.slice(0, 8))
  const payload = codec.decode(buffer.slice(8))
  return { header, payload }
}
