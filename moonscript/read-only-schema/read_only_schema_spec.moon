ReadOnlySchema = require 'read_only_schema'

describe 'read-only-schema', ->
  describe '1. Fall back to defaults', ->
    it 'reads the value the table holds', ->
      settings = ReadOnlySchema.with_defaults {color: 'red', size: 10}, {size: 5}
      assert.are.equal 5, settings.size

    it 'falls back to the default', ->
      settings = ReadOnlySchema.with_defaults {color: 'red', size: 10}, {size: 5}
      assert.are.equal 'red', settings.color

    it 'gives nil when the key is found nowhere', ->
      settings = ReadOnlySchema.with_defaults {color: 'red'}, {}
      assert.is_nil settings.other

    it 'returns the table it was given', ->
      values = {size: 5}
      settings = ReadOnlySchema.with_defaults {color: 'red'}, values
      assert.are.equal values, settings

    it 'works without values', ->
      settings = ReadOnlySchema.with_defaults {color: 'red'}
      assert.are.equal 'red', settings.color

    it 'does not copy the defaults', ->
      defaults = {color: 'red'}
      settings = ReadOnlySchema.with_defaults defaults, {}
      defaults.color = 'blue'
      defaults.shape = 'round'
      assert.are.equal 'blue', settings.color
      assert.are.equal 'round', settings.shape

    it 'stores an assignment in the table, not in the defaults', ->
      defaults = {color: 'red'}
      settings = ReadOnlySchema.with_defaults defaults, {}
      settings.color = 'green'
      assert.are.equal 'green', settings.color
      assert.are.equal 'red', defaults.color

    it 'keeps a value that is false', ->
      settings = ReadOnlySchema.with_defaults {visible: true}, {visible: false}
      assert.is_false settings.visible

  describe '2. Find the defaults', ->
    it 'returns the defaults table', ->
      defaults = {color: 'red', size: 10}
      settings = ReadOnlySchema.with_defaults defaults, {size: 5}
      assert.are.equal defaults, ReadOnlySchema.defaults_of settings

    it 'returns the defaults when there were no values', ->
      defaults = {color: 'red'}
      settings = ReadOnlySchema.with_defaults defaults
      assert.are.equal defaults, ReadOnlySchema.defaults_of settings

    it 'returns nil for a table with no metatable', ->
      assert.is_nil ReadOnlySchema.defaults_of {}

  describe '3. Tell defaults apart', ->
    settings = ReadOnlySchema.with_defaults {color: 'red', size: 10, visible: false}, {size: 5, owner: 'Ada'}

    it 'is true for a value from the defaults', ->
      assert.is_true ReadOnlySchema.is_default settings, 'color'

    it 'is false for a value the table holds', ->
      assert.is_false ReadOnlySchema.is_default settings, 'owner'

    it 'is false for a value that is in both', ->
      assert.is_false ReadOnlySchema.is_default settings, 'size'

    it 'is false for a key that is found nowhere', ->
      assert.is_false ReadOnlySchema.is_default settings, 'other'

    it 'is true for a default that is false', ->
      assert.is_true ReadOnlySchema.is_default settings, 'visible'

    it 'is false for a held value that is false', ->
      held = ReadOnlySchema.with_defaults {visible: true}, {visible: false}
      assert.is_false ReadOnlySchema.is_default held, 'visible'

    it 'is false once the key is assigned', ->
      settings = ReadOnlySchema.with_defaults {color: 'red'}, {}
      settings.color = 'green'
      assert.is_false ReadOnlySchema.is_default settings, 'color'

    it 'is false for a plain table', ->
      assert.is_false ReadOnlySchema.is_default {a: 1}, 'a'
      assert.is_false ReadOnlySchema.is_default {a: 1}, 'b'

  describe '4. Compute values when needed', ->
    it 'starts empty', ->
      assert.is_nil next ReadOnlySchema.lazy -> 1

    it 'computes a value from the key', ->
      squares = ReadOnlySchema.lazy (n) -> n * n
      assert.are.equal 144, squares[12]

    it 'computes a value only once', ->
      calls = 0
      squares = ReadOnlySchema.lazy (n) ->
        calls += 1
        n * n
      assert.are.equal 144, squares[12]
      assert.are.equal 144, squares[12]
      assert.are.equal 1, calls

    it 'computes each key once', ->
      keys = {}
      shouted = ReadOnlySchema.lazy (key) ->
        table.insert keys, key
        key\upper!
      assert.are.equal 'A', shouted.a
      assert.are.equal 'B', shouted.b
      assert.are.equal 'A', shouted.a
      assert.are.same {'a', 'b'}, keys

    it 'stores the computed value in the table', ->
      squares = ReadOnlySchema.lazy (n) -> n * n
      assert.is_nil rawget squares, 5
      assert.are.equal 25, squares[5]
      assert.are.equal 25, rawget squares, 5

    it 'does not compute a value that was assigned', ->
      calls = 0
      squares = ReadOnlySchema.lazy (n) ->
        calls += 1
        n * n
      squares[3] = 100
      assert.are.equal 100, squares[3]
      assert.are.equal 0, calls

    it 'keeps a computed value that is false', ->
      calls = 0
      flags = ReadOnlySchema.lazy ->
        calls += 1
        false
      assert.is_false flags.x
      assert.is_false flags.x
      assert.are.equal 1, calls

  describe '5. Check what is written', ->
    make_person = ->
      ReadOnlySchema.record {
        name: (value) -> type(value) == 'string'
        age: (value) -> type(value) == 'number' and value >= 0
      }

    it 'starts empty', ->
      assert.is_nil make_person!.name

    it 'stores a valid value', ->
      person = make_person!
      person.name = 'Ada'
      assert.are.equal 'Ada', person.name

    it 'stores several fields', ->
      person = make_person!
      person.name = 'Ada'
      person.age = 36
      assert.are.equal 'Ada', person.name
      assert.are.equal 36, person.age

    it 'rejects an invalid value', ->
      person = make_person!
      assert.has.errors (-> person.age = -1), 'invalid value for age'

    it 'rejects a value of the wrong type', ->
      person = make_person!
      assert.has.errors (-> person.name = 42), 'invalid value for name'

    it 'rejects an unknown field', ->
      person = make_person!
      assert.has.errors (-> person.email = 'ada@example.com'), 'unknown field email'

    it 'checks a change to a field that already has a value', ->
      person = make_person!
      person.age = 30
      assert.has.errors (-> person.age = 'old'), 'invalid value for age'

    it 'keeps the old value after a rejected write', ->
      person = make_person!
      person.age = 30
      pcall -> person.age = -5
      assert.are.equal 30, person.age

    it 'allows a valid change', ->
      person = make_person!
      person.age = 30
      person.age = 31
      assert.are.equal 31, person.age

    it 'does not store anything in the returned table itself', ->
      person = make_person!
      person.name = 'Ada'
      assert.is_nil rawget person, 'name'

    it 'keeps each record separate', ->
      first = make_person!
      second = make_person!
      first.name = 'Ada'
      assert.is_nil second.name

  describe '6. Make a table read-only', ->
    it 'reads a value', ->
      config = ReadOnlySchema.read_only {port: 8080}
      assert.are.equal 8080, config.port

    it 'gives nil for a missing key', ->
      config = ReadOnlySchema.read_only {port: 8080}
      assert.is_nil config.host

    it 'refuses to change an existing key', ->
      config = ReadOnlySchema.read_only {port: 8080}
      assert.has.errors (-> config.port = 9090), 'table is read-only'
      assert.are.equal 8080, config.port

    it 'refuses to add a new key', ->
      config = ReadOnlySchema.read_only {port: 8080}
      assert.has.errors (-> config.host = 'x'), 'table is read-only'
      assert.is_nil config.host

    it 'leaves the original table unchanged', ->
      original = {port: 8080}
      config = ReadOnlySchema.read_only original
      pcall -> config.port = 1
      assert.are.same {port: 8080}, original

    it 'shows later changes to the original table', ->
      original = {port: 8080}
      config = ReadOnlySchema.read_only original
      original.port = 9090
      original.host = 'localhost'
      assert.are.equal 9090, config.port
      assert.are.equal 'localhost', config.host

    it 'reads a false value', ->
      config = ReadOnlySchema.read_only {debug: false}
      assert.is_false config.debug

    it 'shows the defaults of a table', ->
      settings = ReadOnlySchema.with_defaults {color: 'red'}, {size: 5}
      view = ReadOnlySchema.read_only settings
      assert.are.equal 'red', view.color
      assert.are.equal 5, view.size
