import Handler, EchoHandler, PrefixHandler, LoudHandler from require 'handler_hierarchy'

contains = (list, wanted) ->
  for item in *list
    return true if item == wanted
  false

describe 'handler-hierarchy', ->
  describe '1. Build the base handler', ->
    it 'stores its name', ->
      assert.are.equal 'base', Handler('base').name

    it 'cannot handle anything', ->
      assert.is_false Handler('base')\can_handle 'ping'

    it 'ignores requests', ->
      assert.are.equal 'base ignored ping', Handler('base')\handle 'ping'

    it 'describes itself', ->
      assert.are.equal 'Handler base', Handler('base')\describe!

  describe '2. Echo everything', ->
    it 'is a subclass of Handler', ->
      assert.are.equal Handler, EchoHandler.__parent

    it 'inherits the constructor', ->
      assert.are.equal 'echo', EchoHandler('echo').name

    it 'can handle anything', ->
      assert.is_true EchoHandler('echo')\can_handle 'anything'

    it 'echoes the request', ->
      assert.are.equal 'echo echoes ping', EchoHandler('echo')\handle 'ping'

    it 'inherits the description', ->
      assert.are.equal 'Handler echo', EchoHandler('echo')\describe!

  describe '3. Handle a prefix', ->
    it 'is a subclass of Handler', ->
      assert.are.equal Handler, PrefixHandler.__parent

    it 'stores the name and the prefix', ->
      handler = PrefixHandler 'users', '/user'
      assert.are.equal 'users', handler.name
      assert.are.equal '/user', handler.prefix

    it 'can handle a request that starts with the prefix', ->
      assert.is_true PrefixHandler('users', '/user')\can_handle '/user/42'

    it 'can handle a request that is exactly the prefix', ->
      assert.is_true PrefixHandler('users', '/user')\can_handle '/user'

    it 'cannot handle a request with the prefix in the middle', ->
      assert.is_false PrefixHandler('users', '/user')\can_handle '/admin/user'

    it 'treats the prefix literally', ->
      assert.is_false PrefixHandler('v', '/a.b')\can_handle '/aXb'

    it 'cannot handle a request shorter than the prefix', ->
      assert.is_false PrefixHandler('users', '/user')\can_handle '/us'

    it 'accepts a matching request', ->
      handler = PrefixHandler 'users', '/user'
      assert.are.equal 'users accepts /user/42', handler\handle '/user/42'

    it 'ignores other requests', ->
      handler = PrefixHandler 'users', '/user'
      assert.are.equal 'users ignored /home', handler\handle '/home'

  describe '4. Describe the prefix', ->
    it 'adds the prefix to the description', ->
      handler = PrefixHandler 'users', '/user'
      assert.are.equal 'Handler users (prefix: /user)', handler\describe!

  describe '5. Echo loudly', ->
    it 'is a subclass of EchoHandler', ->
      assert.are.equal EchoHandler, LoudHandler.__parent

    it 'echoes in upper case', ->
      assert.are.equal 'loud echoes PING', LoudHandler('loud')\handle 'ping'

    it 'can echo quietly', ->
      assert.are.equal 'loud echoes Ping', LoudHandler('loud')\quietly 'Ping'

    it 'inherits from the whole chain', ->
      handler = LoudHandler 'loud'
      assert.is_true handler\can_handle 'ping'
      assert.are.equal 'Handler loud', handler\describe!

  describe '6. Set priorities', ->
    it 'gives each class its priority', ->
      assert.are.equal 1, Handler('a').priority
      assert.are.equal 0, EchoHandler('b').priority
      assert.are.equal 5, PrefixHandler('c', '/').priority
      assert.are.equal 0, LoudHandler('d').priority

    it 'inherits the priority in a new subclass', ->
      class QuietHandler extends EchoHandler
      assert.are.equal 0, QuietHandler('q').priority

    it 'boosts a handler by ten', ->
      handler = PrefixHandler 'c', '/'
      handler\boost!
      assert.are.equal 15, handler.priority
      handler\boost!
      assert.are.equal 25, handler.priority

    it 'boosts only that handler', ->
      first = EchoHandler 'first'
      second = EchoHandler 'second'
      first\boost!
      assert.are.equal 10, first.priority
      assert.are.equal 0, second.priority
      assert.are.equal 0, EchoHandler('third').priority

    it 'can boost every kind of handler', ->
      for handler in *{Handler('a'), EchoHandler('b'), LoudHandler('d')}
        before = handler.priority
        handler\boost!
        assert.are.equal before + 10, handler.priority

  describe '7. Keep a register', ->
    it 'lists the subclasses', ->
      assert.is_true contains Handler.registry, 'EchoHandler'
      assert.is_true contains Handler.registry, 'PrefixHandler'
      assert.is_true contains Handler.registry, 'LoudHandler'

    it 'does not list Handler itself', ->
      assert.is_table Handler.registry
      assert.is_false contains Handler.registry, 'Handler'

    it 'adds a new direct subclass', ->
      class SilentHandler extends Handler
      assert.is_true contains Handler.registry, 'SilentHandler'

    it 'adds a new indirect subclass', ->
      class HealthHandler extends LoudHandler
      assert.is_true contains Handler.registry, 'HealthHandler'
