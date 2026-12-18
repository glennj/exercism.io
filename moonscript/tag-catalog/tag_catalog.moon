List = require 'pl.List'
Set = require 'pl.Set'
tablex = require 'pl.tablex'
import p from require 'moon'

-- Task 1: Write the headline
headline = (items, count) ->
  list = List [item for item in *items]
  part = list\slice 1, count
  names = part\map (item) -> item.name
  names\join ", "

-- Task 2: Find the affordable items
affordable = (items, limit) ->
  -- Return a list of the names of the items with a price up to the limit.
  list = List [item for item in *items]
  cheap = list\filter (item) -> item.price <= limit
  cheap\map (item) -> item.name

-- Task 3: Add up the prices
total_price = (items) ->
  -- Return the sum of the prices of the items.
  list = List {0, table.unpack [item for item in *items]}
  list\reduce (total, item) -> total + item.price

-- Task 4: Find the shared tags
shared_tags = (first, second) ->
  p {:first, :second}
  Set(first.tags) * Set(second.tags)

-- Task 5: Collect all the tags
all_tags = (items) ->
  return Set! if #items == 0
  sets = List [Set item.tags for item in *items]
  sets\reduce (all, set) -> all + set

-- Task 6: Check the required tags
has_all_tags = (item, wanted) ->
  Set(wanted) < Set(item.tags)  -- subset

-- Task 7: Take a snapshot
snapshot = (item) ->
  tablex.deepcopy item

-- Task 8: Find the changed fields
changed_fields = (before, after) ->
  all_keys = tablex.keys tablex.merge before, after, true
  changed = all_keys\filter (k) -> not tablex.deepcompare before[k], after[k]
  changed\sort!

-- Task 9: Fill in the defaults
with_defaults = (details, defaults) ->
  tablex.merge defaults, details, true


{:headline, :affordable, :total_price, :shared_tags, :all_tags,
 :has_all_tags, :snapshot, :changed_fields, :with_defaults}
