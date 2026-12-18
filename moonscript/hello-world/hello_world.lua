require("moonscript")
local hello
hello = function()
  return 'Hello, World!'
end
return {
  hello = hello
}
