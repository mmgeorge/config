export function preview(pixels, filters) {
  let output = filters.crop(pixels)
  output = filters.smooth(output)
  output = filters.smooth(output)
  output = filters.sharpen(output)
  return output
}
