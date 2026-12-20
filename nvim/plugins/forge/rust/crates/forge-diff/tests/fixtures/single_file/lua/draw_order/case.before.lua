local function paint(canvas, layer)
  canvas:clear(layer.paper)
  canvas:draw(layer.paper)
  canvas:draw(layer.labels)
  canvas:draw(layer.grid)
  canvas:present()
end

return paint
