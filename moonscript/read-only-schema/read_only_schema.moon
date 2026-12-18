-- Task 1: Fall back to defaults
with_defaults = (defaults, values = {}) ->
  setmetatable values, {__index: defaults}

-- Task 2: Find the defaults
defaults_of = (tbl) ->
  meta = getmetatable(tbl) or {}
  meta.__index

-- Task 3: Tell defaults apart
is_default = (tbl, key) ->
  rawget(tbl, key) == nil and tbl[key] != nil

-- Task 4: Compute values when needed
lazy = (compute) ->
  setmetatable {}, {
    __index: (tbl, key) ->
      value = compute key
      rawset tbl, key, value
      value
  }

-- Task 5: Check what is written
record = (validators) ->
  backing_data = {}
  setmetatable {}, {
    __index: backing_data,
    __newindex: (tbl, key, val) ->
      error "unknown field #{key}" if validators[key] == nil
      error "invalid value for #{key}" unless validators[key](val)
      rawset backing_data, key, val 
  }

-- Task 6: Make a table read-only
read_only = (tbl) ->
  setmetatable {}, {
    __index: tbl,
    __newindex: -> error "table is read-only" -- don't care what args are given
  }

{
  :with_defaults
  :defaults_of
  :is_default
  :lazy
  :record
  :read_only
}
