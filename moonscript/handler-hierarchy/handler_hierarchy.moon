import p from require 'moon'

-- Task 1: Build the base handler
class Handler
  -- Task 7: add the registry and the hook that fills it.
  @registry = {}
  @__inherited: (klass) => table.insert @registry, klass.__name

  -- Task 6: add the shared priority and the `boost` method.
  priority: 1

  -- Task 1
  new: (@name) =>

  can_handle: (request) =>
    -- The base handler cannot handle anything.
    false

  handle: (request) =>
    -- Say that the request was ignored.
    @name .. " ignored " .. request

  describe: =>
    -- Return a short description of the handler.
    -- making it dynamic uses the object's class name, not necessarily "Handler"
    -- "#{@@.__name} #{@name}"
    "Handler #{@name}"

  boost: => @priority += 10

-- Task 2: Echo everything
class EchoHandler extends Handler
  priority: 0
  can_handle: (request) => true
  handle: (request) => @name .. " echoes " .. request

-- Task 3: Handle a prefix
class PrefixHandler extends Handler
  priority: 5
  new: (name, @prefix) =>
    super name

  can_handle: (request) => 
    @prefix == request\sub 1, #@prefix
    
  handle: (request) =>
    if @\can_handle request
      @name .. " accepts " .. request
    else
      super request

  -- Task 4: Describe the prefix
  describe: =>
    "#{super!} (prefix: #{@prefix})"

-- Task 5: Echo loudly
class LoudHandler extends EchoHandler
  handle: (request) => super request\upper!
  quietly: (request) => super\handle request

{
  :Handler
  :EchoHandler
  :PrefixHandler
  :LoudHandler
}
