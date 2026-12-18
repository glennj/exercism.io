Traits = require 'trait_composer'

class Creature
  new: (@name) =>

class Cat extends Creature

class Kitten extends Cat

class Dog extends Creature

describe 'trait-composer', ->
  describe '1. Name the kind', ->
    it 'names the class of an instance', ->
      assert.are.equal 'Cat', Traits.kind_of Cat 'Tom'

    it 'names the exact class of an instance of a subclass', ->
      assert.are.equal 'Kitten', Traits.kind_of Kitten 'Tim'

    it 'says "class" for a class', ->
      assert.are.equal 'class', Traits.kind_of Cat

    it 'gives the Lua type name for a number', ->
      assert.are.equal 'number', Traits.kind_of 42

    it 'gives the Lua type name for a string', ->
      assert.are.equal 'string', Traits.kind_of 'Tom'

    it 'gives the Lua type name for a plain table', ->
      assert.are.equal 'table', Traits.kind_of {name: 'Tom'}

    it 'gives the Lua type name for a function', ->
      assert.are.equal 'function', Traits.kind_of -> 1

    it 'gives the Lua type name for nil', ->
      assert.are.equal 'nil', Traits.kind_of nil

  describe '2. Check the kind', ->
    it 'is true for an instance of the class', ->
      assert.is_true Traits.is_kind_of Cat('Tom'), Cat

    it 'is true for an instance of a subclass', ->
      assert.is_true Traits.is_kind_of Kitten('Tim'), Cat

    it 'is true across more than one level', ->
      assert.is_true Traits.is_kind_of Kitten('Tim'), Creature

    it 'is false for an instance of a parent class', ->
      assert.is_falsy Traits.is_kind_of Cat('Tom'), Kitten

    it 'is false for an unrelated class', ->
      assert.is_falsy Traits.is_kind_of Dog('Rex'), Cat

    it 'is false for a number', ->
      assert.is_falsy Traits.is_kind_of 42, Cat

    it 'is false for a plain table', ->
      assert.is_falsy Traits.is_kind_of {name: 'Tom'}, Cat

    it 'is false for a class', ->
      assert.is_falsy Traits.is_kind_of Cat, Cat

    it 'is false for nil', ->
      assert.is_falsy Traits.is_kind_of nil, Cat

  describe '3. Group the creatures', ->
    it 'starts a missing group as an empty list', ->
      groups = Traits.new_groups!
      assert.are.same {}, groups.Cat

    it 'adds an item to the group of its kind', ->
      groups = Traits.new_groups!
      tom = Cat 'Tom'
      Traits.add_to_group groups, tom
      assert.are.equal 1, #groups.Cat
      assert.are.equal tom, groups.Cat[1]

    it 'keeps the items of the same kind together, in order', ->
      groups = Traits.new_groups!
      tom = Cat 'Tom'
      rex = Dog 'Rex'
      kit = Cat 'Kit'
      Traits.add_to_group groups, tom
      Traits.add_to_group groups, rex
      Traits.add_to_group groups, kit
      assert.are.same {tom, kit}, groups.Cat
      assert.are.same {rex}, groups.Dog

    it 'groups a subclass by its own name', ->
      groups = Traits.new_groups!
      Traits.add_to_group groups, Kitten 'Tim'
      assert.are.equal 1, #groups.Kitten
      assert.are.same {}, groups.Cat

    it 'groups values that are not instances by their type', ->
      groups = Traits.new_groups!
      Traits.add_to_group groups, 7
      Traits.add_to_group groups, 8
      Traits.add_to_group groups, 'seven'
      assert.are.same {7, 8}, groups.number
      assert.are.same {'seven'}, groups.string

    it 'returns the groups', ->
      groups = Traits.new_groups!
      assert.are.equal groups, Traits.add_to_group groups, Cat 'Tom'

    it 'does not share the lists between sets of groups', ->
      first = Traits.new_groups!
      second = Traits.new_groups!
      Traits.add_to_group first, Cat 'Tom'
      assert.are.same {}, second.Cat

  describe '4. Merge the settings', ->
    it 'gives an empty table for no layers', ->
      assert.are.same {}, Traits.merge_settings {}

    it 'copies a single layer', ->
      layer = {volume: 5, theme: 'dark'}
      merged = Traits.merge_settings {layer}
      assert.are.same {volume: 5, theme: 'dark'}, merged
      assert.are_not.equal layer, merged

    it 'combines the keys of two layers', ->
      merged = Traits.merge_settings {{volume: 5}, {theme: 'dark'}}
      assert.are.same {volume: 5, theme: 'dark'}, merged

    it 'lets a later layer win', ->
      merged = Traits.merge_settings {{volume: 5, theme: 'light'}, {theme: 'dark'}}
      assert.are.same {volume: 5, theme: 'dark'}, merged

    it 'applies three layers in order', ->
      merged = Traits.merge_settings {{a: 1, b: 1, c: 1}, {b: 2, c: 2}, {c: 3}}
      assert.are.same {a: 1, b: 2, c: 3}, merged

    it 'does not change the layers', ->
      first = {volume: 5}
      second = {volume: 7, theme: 'dark'}
      Traits.merge_settings {first, second}
      assert.are.same {volume: 5}, first
      assert.are.same {volume: 7, theme: 'dark'}, second

    it 'gives a new table each time', ->
      layers = {{volume: 5}, {theme: 'dark'}}
      assert.are_not.equal Traits.merge_settings(layers), Traits.merge_settings(layers)

  describe '5. Compose a duck', ->
    it 'can swim at the depth it was made with', ->
      duck = Traits.Duck 'Donald', 3
      assert.are.equal 'Donald swims at depth 3', duck\swim!

    it 'swims at the default depth when no depth is given', ->
      duck = Traits.Duck 'Daisy'
      assert.are.equal 'Daisy swims at depth 1', duck\swim!

    it 'can fly at the default altitude', ->
      duck = Traits.Duck 'Donald', 3
      assert.are.equal 'Donald flies at altitude 10', duck\fly!

    it 'keeps its own name', ->
      duck = Traits.Duck 'Donald'
      assert.are.equal 'Donald', duck.name

    it 'is a duck, and not a swimmer or a flyer', ->
      duck = Traits.Duck 'Donald'
      assert.is_true Traits.is_kind_of duck, Traits.Duck
      assert.is_false Traits.is_kind_of duck, Traits.Swimmer
      assert.is_false Traits.is_kind_of duck, Traits.Flyer

    it 'does not give the abilities to other ducks', ->
      first = Traits.Duck 'Donald', 3
      second = Traits.Duck 'Daisy', 9
      assert.are.equal 'Donald swims at depth 3', first\swim!
      assert.are.equal 'Daisy swims at depth 9', second\swim!

  describe '6. Share a logger', ->
    new_logger = ->
      {
        entries: {}
        log: (message) =>
          @entries[#@entries + 1] = message
      }

    it 'returns the target', ->
      target = {}
      assert.are.equal target, Traits.attach_log target, new_logger!

    it 'gives the target a log method', ->
      target = Traits.attach_log {}, new_logger!
      assert.are.equal 'function', type target.log

    it 'writes the message to the logger', ->
      logger = new_logger!
      target = Traits.attach_log {}, logger
      target\log 'started'
      assert.are.same {'started'}, logger.entries

    it 'shares one logger between several targets', ->
      logger = new_logger!
      first = Traits.attach_log {}, logger
      second = Traits.attach_log {}, logger
      first\log 'one'
      second\log 'two'
      assert.are.same {'one', 'two'}, logger.entries

    it 'does not copy the entries to the target', ->
      logger = new_logger!
      target = Traits.attach_log {}, logger
      target\log 'started'
      assert.is_nil target.entries

    it 'does not copy other methods of the logger', ->
      logger = new_logger!
      logger.clear = => @entries = {}
      target = Traits.attach_log {}, logger
      assert.is_nil target.clear

    it 'works on an instance of a class', ->
      logger = new_logger!
      cat = Traits.attach_log Cat('Tom'), logger
      cat\log 'meow'
      assert.are.same {'meow'}, logger.entries

  describe '7. Hand out callbacks', ->
    class Counter
      new: =>
        @count = 0

      increment: (by = 1) =>
        @count += by
        @count

    it 'gives a method that needs no object', ->
      counter = Counter!
      increment = Traits.callbacks_of(counter).increment
      increment!
      increment!
      assert.are.equal 2, counter.count

    it 'passes the arguments on', ->
      counter = Counter!
      callbacks = Traits.callbacks_of counter
      callbacks.increment 5
      assert.are.equal 5, counter.count

    it 'returns the result of the method', ->
      counter = Counter!
      increment = Traits.callbacks_of(counter).increment
      assert.are.equal 3, increment 3

    it 'keeps the callbacks of different objects apart', ->
      first = Counter!
      second = Counter!
      Traits.callbacks_of(first).increment 4
      Traits.callbacks_of(second).increment 1
      assert.are.equal 4, first.count
      assert.are.equal 1, second.count

    it 'gives other fields as they are', ->
      counter = Counter!
      counter.label = 'clicks'
      assert.are.equal 'clicks', Traits.callbacks_of(counter).label
