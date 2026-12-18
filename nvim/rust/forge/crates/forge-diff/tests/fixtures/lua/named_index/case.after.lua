local function theme(colors, shade)
  local color = colors[shade]
  if not color then color = colors.default end
  return color
end

return theme
