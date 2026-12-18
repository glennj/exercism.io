local colors
colors = function()
  return {
    'black',
    'brown',
    'red',
    'orange',
    'yellow',
    'green',
    'blue',
    'violet',
    'grey',
    'white'
  }
end
local color_code
color_code = function(color)
  for i, c in ipairs(colors()) do
    if c == color then
      return i - 1
    end
  end
  return -1
end
return {
  colors = colors,
  color_code = color_code
}
