Set = require 'pl.Set'
Catalog = require 'tag_catalog'

new_items = ->
  {
    {name: 'pen', price: 3, tags: {'office', 'blue'}}
    {name: 'lamp', price: 25, tags: {'home', 'office'}}
    {name: 'mug', price: 8, tags: {'home', 'blue', 'gift'}}
    {name: 'desk', price: 120, tags: {'office', 'home'}}
  }

new_details = ->
  {color: 'blue', stock: 4, size: {w: 4, h: 2}}

describe 'tag-catalog', ->
  describe '1. Write the headline', ->
    it 'joins the names of the first items', ->
      assert.are.equal 'pen, lamp', Catalog.headline new_items!, 2

    it 'uses a single name without a separator', ->
      assert.are.equal 'pen', Catalog.headline new_items!, 1

    it 'gives every name when the count is larger than the list', ->
      assert.are.equal 'pen, lamp, mug, desk', Catalog.headline new_items!, 10

    it 'gives an empty string for a count of zero', ->
      assert.are.equal '', Catalog.headline new_items!, 0

    it 'gives an empty string for no items', ->
      assert.are.equal '', Catalog.headline {}, 3

    it 'does not change the items', ->
      items = new_items!
      Catalog.headline items, 2
      assert.are.same new_items!, items

  describe '2. Find the affordable items', ->
    it 'lists the names of the items up to the limit', ->
      assert.are.same {'pen', 'mug'}, Catalog.affordable new_items!, 10

    it 'includes an item that costs exactly the limit', ->
      assert.are.same {'pen', 'lamp', 'mug'}, Catalog.affordable new_items!, 25

    it 'keeps the order of the items', ->
      assert.are.same {'pen', 'lamp', 'mug', 'desk'}, Catalog.affordable new_items!, 500

    it 'gives an empty list when nothing is cheap enough', ->
      assert.are.same {}, Catalog.affordable new_items!, 1

    it 'gives an empty list for no items', ->
      assert.are.same {}, Catalog.affordable {}, 100

    it 'does not change the items', ->
      items = new_items!
      Catalog.affordable items, 10
      assert.are.same new_items!, items

  describe '3. Add up the prices', ->
    it 'adds up the prices of all items', ->
      assert.are.equal 156, Catalog.total_price new_items!

    it 'gives the price of a single item', ->
      assert.are.equal 3, Catalog.total_price {{name: 'pen', price: 3, tags: {}}}

    it 'gives zero for no items', ->
      assert.are.equal 0, Catalog.total_price {}

    it 'adds prices with decimals', ->
      items = {{name: 'a', price: 1.5, tags: {}}, {name: 'b', price: 2.25, tags: {}}}
      assert.are.equal 3.75, Catalog.total_price items

    it 'does not change the items', ->
      items = new_items!
      Catalog.total_price items
      assert.are.same new_items!, items

  describe '4. Find the shared tags', ->
    it 'gives the tags that both items have', ->
      items = new_items!
      shared = Catalog.shared_tags items[1], items[2]
      assert.are.equal Set({'office'}), shared

    it 'gives more than one shared tag', ->
      items = new_items!
      shared = Catalog.shared_tags items[2], items[4]
      assert.are.equal Set({'home', 'office'}), shared

    it 'gives an empty set when no tag is shared', ->
      pen = {name: 'pen', price: 3, tags: {'office'}}
      mug = {name: 'mug', price: 8, tags: {'home'}}
      shared = Catalog.shared_tags pen, mug
      assert.are.equal 0, #shared
      assert.are.equal getmetatable(Set!), getmetatable shared

    it 'gives every tag for an item and itself', ->
      items = new_items!
      shared = Catalog.shared_tags items[3], items[3]
      assert.are.equal Set({'home', 'blue', 'gift'}), shared

    it 'counts a tag that is listed twice once', ->
      first = {name: 'a', price: 1, tags: {'x', 'x', 'y'}}
      second = {name: 'b', price: 1, tags: {'x', 'x'}}
      assert.are.equal 1, #Catalog.shared_tags first, second

    it 'does not change the tags', ->
      items = new_items!
      Catalog.shared_tags items[1], items[2]
      assert.are.same new_items!, items

  describe '5. Collect all the tags', ->
    it 'gives every tag of every item', ->
      assert.are.equal Set({'office', 'blue', 'home', 'gift'}), Catalog.all_tags new_items!

    it 'counts a tag once, however many items have it', ->
      assert.are.equal 4, #Catalog.all_tags new_items!

    it 'gives the tags of a single item', ->
      items = {{name: 'pen', price: 3, tags: {'office', 'blue'}}}
      assert.are.equal Set({'office', 'blue'}), Catalog.all_tags items

    it 'gives an empty set for no items', ->
      result = Catalog.all_tags {}
      assert.are.equal 0, #result
      assert.are.equal getmetatable(Set!), getmetatable result

    it 'does not change the tags of the items', ->
      items = new_items!
      Catalog.all_tags items
      assert.are.same new_items!, items

  describe '6. Check the required tags', ->
    it 'is true when the item has every wanted tag', ->
      items = new_items!
      assert.is_true Catalog.has_all_tags items[3], {'home', 'gift'}

    it 'is false when one wanted tag is missing', ->
      items = new_items!
      assert.is_false Catalog.has_all_tags items[3], {'home', 'office'}

    it 'is true when the wanted tags are exactly the tags of the item', ->
      items = new_items!
      assert.is_true Catalog.has_all_tags items[1], {'blue', 'office'}

    it 'is true when no tag is wanted', ->
      items = new_items!
      assert.is_true Catalog.has_all_tags items[1], {}

    it 'is false for a tag that no item has', ->
      items = new_items!
      assert.is_false Catalog.has_all_tags items[1], {'unknown'}

    it 'is false when the item has fewer tags than wanted', ->
      items = new_items!
      assert.is_false Catalog.has_all_tags items[1], {'office', 'blue', 'home'}

    it 'ignores a wanted tag that is listed twice', ->
      items = new_items!
      assert.is_true Catalog.has_all_tags items[1], {'blue', 'blue'}

  describe '7. Take a snapshot', ->
    it 'has the same content as the item', ->
      item = {name: 'pen', price: 3, tags: {'office', 'blue'}, details: new_details!}
      assert.are.same item, Catalog.snapshot item

    it 'is another table', ->
      item = {name: 'pen', price: 3, tags: {'office'}, details: new_details!}
      assert.are_not.equal item, Catalog.snapshot item

    it 'does not share the tags', ->
      item = {name: 'pen', price: 3, tags: {'office'}, details: new_details!}
      copy = Catalog.snapshot item
      assert.are_not.equal item.tags, copy.tags

    it 'does not share the tables inside the details', ->
      item = {name: 'pen', price: 3, tags: {'office'}, details: new_details!}
      copy = Catalog.snapshot item
      assert.are_not.equal item.details.size, copy.details.size

    it 'does not change when the item changes later', ->
      item = {name: 'pen', price: 3, tags: {'office'}, details: new_details!}
      copy = Catalog.snapshot item
      item.tags[1] = 'home'
      item.details.size.w = 99
      item.price = 4
      assert.are.equal 'office', copy.tags[1]
      assert.are.equal 4, copy.details.size.w
      assert.are.equal 3, copy.price

  describe '8. Find the changed fields', ->
    it 'gives an empty list when nothing changed', ->
      assert.are.same {}, Catalog.changed_fields new_details!, new_details!

    it 'gives the name of a field with a new value', ->
      after = new_details!
      after.color = 'red'
      assert.are.same {'color'}, Catalog.changed_fields new_details!, after

    it 'gives the names in sorted order', ->
      after = new_details!
      after.stock = 0
      after.color = 'red'
      assert.are.same {'color', 'stock'}, Catalog.changed_fields new_details!, after

    it 'gives the name of a field with a changed table inside', ->
      after = new_details!
      after.size.w = 5
      assert.are.same {'size'}, Catalog.changed_fields new_details!, after

    it 'does not report a table inside with the same content', ->
      after = new_details!
      after.size = {h: 2, w: 4}
      assert.are.same {}, Catalog.changed_fields new_details!, after

    it 'gives the name of an added field', ->
      after = new_details!
      after.weight = 10
      assert.are.same {'weight'}, Catalog.changed_fields new_details!, after

    it 'gives the name of a removed field', ->
      after = new_details!
      after.stock = nil
      assert.are.same {'stock'}, Catalog.changed_fields new_details!, after

    it 'gives the name of a field with another kind of value', ->
      after = new_details!
      after.stock = '4'
      assert.are.same {'stock'}, Catalog.changed_fields new_details!, after

    it 'gives the name of a field that changed to or from false', ->
      assert.are.same {'visible'}, Catalog.changed_fields {visible: false}, {}
      assert.are.same {'visible'}, Catalog.changed_fields {}, {visible: false}

    it 'gives every field when one table is empty', ->
      assert.are.same {'color', 'size', 'stock'}, Catalog.changed_fields {}, new_details!

    it 'does not change the tables', ->
      before = new_details!
      after = new_details!
      after.color = 'red'
      Catalog.changed_fields before, after
      assert.are.same new_details!, before
      assert.are.equal 'red', after.color
      assert.are.same {color: 'red', stock: 4, size: {w: 4, h: 2}}, after

  describe '9. Fill in the defaults', ->
    defaults = -> {color: 'grey', stock: 0, visible: true}

    it 'uses the value of the details when there is one', ->
      result = Catalog.with_defaults {color: 'blue'}, defaults!
      assert.are.equal 'blue', result.color

    it 'uses the default when the details has no value', ->
      result = Catalog.with_defaults {color: 'blue'}, defaults!
      assert.are.equal 0, result.stock
      assert.is_true result.visible

    it 'has the fields of both tables, and no others', ->
      result = Catalog.with_defaults {color: 'blue', weight: 5}, defaults!
      assert.are.same {color: 'blue', stock: 0, visible: true, weight: 5}, result

    it 'keeps a value of false from the details', ->
      result = Catalog.with_defaults {visible: false}, defaults!
      assert.is_false result.visible

    it 'gives the defaults for empty details', ->
      assert.are.same defaults!, Catalog.with_defaults {}, defaults!

    it 'gives the details when there are no defaults', ->
      assert.are.same {color: 'blue'}, Catalog.with_defaults {color: 'blue'}, {}

    it 'does not change the details or the defaults', ->
      details = {color: 'blue'}
      base = defaults!
      Catalog.with_defaults details, base
      assert.are.same {color: 'blue'}, details
      assert.are.same defaults!, base

    it 'gives a new table each time', ->
      details = {color: 'blue'}
      base = defaults!
      result = Catalog.with_defaults details, base
      assert.are_not.equal details, result
      assert.are_not.equal base, result
