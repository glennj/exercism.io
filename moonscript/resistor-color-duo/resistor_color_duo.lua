local color_code
color_code = require('./resistor_color').color_code
local value
value = function(band1, band2)
  return 10 * color_code(band1) + color_code(band2)
end
return {
  value = value
}
