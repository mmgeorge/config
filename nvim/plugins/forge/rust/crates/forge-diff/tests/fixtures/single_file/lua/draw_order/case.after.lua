local function paint(canvas, layer)
  canvas:clear(layer.paper)
  canvas:draw(layer.paper)
  canvas:draw(layer.grid)
  canvas:draw(layer.labels)
  canvas:present()
end

return paint
