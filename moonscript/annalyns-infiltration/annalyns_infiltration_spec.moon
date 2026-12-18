Annalyn = require 'annalyns_infiltration'

describe 'annalyns-infiltration', ->
  describe '1. Check if a fast attack can be made', ->
    it 'is false when knight is awake', ->
      assert.are.equal false, Annalyn.can_fast_attack true

    it 'is true when knight is sleeping', ->
      assert.are.equal true, Annalyn.can_fast_attack false

  describe '2. Check if the group can be spied upon', ->
    it 'is false when everyone is sleeping', ->
      assert.are.equal false, Annalyn.can_spy false, false, false

    it 'is true when only knight is awake', ->
      assert.are.equal true, Annalyn.can_spy true, false, false

    it 'is true when only archer is awake', ->
      assert.are.equal true, Annalyn.can_spy false, true, false

    it 'is true when only prisoner is awake', ->
      assert.are.equal true, Annalyn.can_spy false, false, true

    it 'is true when knight and archer are awake', ->
      assert.are.equal true, Annalyn.can_spy true, true, false

    it 'is true when everyone is awake', ->
      assert.are.equal true, Annalyn.can_spy true, true, true

  describe '3. Check if the prisoner can be signalled', ->
    it 'is false when archer and prisoner are both sleeping', ->
      assert.are.equal false, Annalyn.can_signal_prisoner false, false

    it 'is false when archer is awake and prisoner is sleeping', ->
      assert.are.equal false, Annalyn.can_signal_prisoner true, false

    it 'is false when archer and prisoner are both awake', ->
      assert.are.equal false, Annalyn.can_signal_prisoner true, true

    it 'is true when archer is sleeping and prisoner is awake', ->
      assert.are.equal true, Annalyn.can_signal_prisoner false, true

  describe '4. Check if the prisoner can be freed', ->
    it 'is false when everyone is sleeping and pet dog is absent', ->
      assert.are.equal false, Annalyn.can_free_prisoner false, false, false, false

    it 'is true when everyone is sleeping and pet dog is present', ->
      assert.are.equal true, Annalyn.can_free_prisoner false, false, false, true

    it 'is true when only prisoner is awake and pet dog is absent', ->
      assert.are.equal true, Annalyn.can_free_prisoner false, false, true, false

    it 'is true when only prisoner is awake and pet dog is present', ->
      assert.are.equal true, Annalyn.can_free_prisoner false, false, true, true

    it 'is false when only archer is awake and pet dog is absent', ->
      assert.are.equal false, Annalyn.can_free_prisoner false, true, false, false

    it 'is false when only archer is awake and pet dog is present', ->
      assert.are.equal false, Annalyn.can_free_prisoner false, true, false, true

    it 'is false when archer and prisoner are awake and pet dog is absent', ->
      assert.are.equal false, Annalyn.can_free_prisoner false, true, true, false

    it 'is false when archer and prisoner are awake and pet dog is present', ->
      assert.are.equal false, Annalyn.can_free_prisoner false, true, true, true

    it 'is false when only knight is awake and pet dog is absent', ->
      assert.are.equal false, Annalyn.can_free_prisoner true, false, false, false

    it 'is true when only knight is awake and pet dog is present', ->
      assert.are.equal true, Annalyn.can_free_prisoner true, false, false, true

    it 'is false when knight and prisoner are awake and pet dog is absent', ->
      assert.are.equal false, Annalyn.can_free_prisoner true, false, true, false

    it 'is true when knight and prisoner are awake and pet dog is present', ->
      assert.are.equal true, Annalyn.can_free_prisoner true, false, true, true

    it 'is false when knight and archer are awake and pet dog is absent', ->
      assert.are.equal false, Annalyn.can_free_prisoner true, true, false, false

    it 'is false when knight and archer are awake and pet dog is present', ->
      assert.are.equal false, Annalyn.can_free_prisoner true, true, false, true

    it 'is false when everyone is awake and pet dog is absent', ->
      assert.are.equal false, Annalyn.can_free_prisoner true, true, true, false

    it 'is false when everyone is awake and pet dog is present', ->
      assert.are.equal false, Annalyn.can_free_prisoner true, true, true, true

  describe '5. Determine the mission codename', ->
    it 'returns the given codename when provided', ->
      assert.are.equal 'Shadow', Annalyn.mission_codename 'Shadow'

    it 'falls back to Operation Dawn when codename is nil', ->
      assert.are.equal 'Operation Dawn', Annalyn.mission_codename nil

    it 'falls back to Operation Dawn when codename is false', ->
      assert.are.equal 'Operation Dawn', Annalyn.mission_codename false

    it 'preserves an empty string because empty strings are truthy', ->
      assert.are.equal '', Annalyn.mission_codename ''
