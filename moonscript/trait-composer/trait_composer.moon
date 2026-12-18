moon = require 'moon'

-- Task 1: Name the kind
kind_of = (value) ->
  t = moon.type value
  if moon.is_instance value then t.__name else t

-- Task 2: Check the kind
is_kind_of = (value, cls) ->
  moon.is_instance(value) and moon.is_instance_of value, cls

-- Task 3: Group the creatures
new_groups = ->
  moon.defaultbl (t, k) -> {}

add_to_group = (groups, item) ->
  table.insert groups[kind_of item], item
  groups

-- Task 4: Merge the settings
merge_settings = (layers) ->
  moon.fold {{}, table.unpack layers}, (acc, t) ->
    moon.mixin_table acc, t
    acc

-- Tasks 5 and 6 use these traits, which are provided and do not need to change.
class Swimmer
  new: (@depth = 1) =>

  swim: =>
    "#{@name} swims at depth #{@depth}"

class Flyer
  new: (@altitude = 10) =>

  fly: =>
    "#{@name} flies at altitude #{@altitude}"

-- Task 5: Compose a duck
class Duck
  new: (@name, depth) =>
    moon.mixin @, Swimmer, depth
    moon.mixin @, Flyer

-- Task 6: Share a logger
attach_log = (target, logger) ->
  moon.mixin_object target, logger, {"log"}
  target

-- Task 7: Hand out callbacks
callbacks_of = (object) ->
  moon.bind_methods object

{:kind_of, :is_kind_of, :new_groups, :add_to_group, :merge_settings,
 :Swimmer, :Flyer, :Duck, :attach_log, :callbacks_of}
