CarsAssemble = require 'cars_assemble'

describe 'cars-assemble', ->
  describe '1. Calculate the production rate per hour', ->
    it 'is zero for speed 0', ->
      assert.is.near 0.0, CarsAssemble.production_rate_per_hour(0), 1e-6

    it 'calculates rate for speed 1 at 100% success', ->
      assert.is.near 221.0, CarsAssemble.production_rate_per_hour(1), 1e-6

    it 'calculates rate for speed 4 at 100% success', ->
      assert.is.near 884.0, CarsAssemble.production_rate_per_hour(4), 1e-6

    it 'calculates rate for speed 5 at 90% success', ->
      assert.is.near 994.5, CarsAssemble.production_rate_per_hour(5), 1e-6

    it 'calculates rate for speed 6 at 90% success', ->
      assert.is.near 1193.4, CarsAssemble.production_rate_per_hour(6), 1e-6

    it 'calculates rate for speed 8 at 90% success', ->
      assert.is.near 1591.2, CarsAssemble.production_rate_per_hour(8), 1e-6

    it 'calculates rate for speed 9 at 77% success', ->
      assert.is.near 1531.53, CarsAssemble.production_rate_per_hour(9), 1e-6

    it 'calculates rate for speed 10 at 77% success', ->
      assert.is.near 1701.7, CarsAssemble.production_rate_per_hour(10), 1e-6

  describe '2. Calculate the number of working items produced per minute', ->
    it 'is zero for speed 0', ->
      assert.are.equal 0, CarsAssemble.working_items_per_minute 0

    it 'calculates working items for speed 1', ->
      assert.are.equal 3, CarsAssemble.working_items_per_minute 1

    it 'calculates working items for speed 5', ->
      assert.are.equal 16, CarsAssemble.working_items_per_minute 5

    it 'calculates working items for speed 6', ->
      assert.are.equal 19, CarsAssemble.working_items_per_minute 6

    it 'calculates working items for speed 8', ->
      assert.are.equal 26, CarsAssemble.working_items_per_minute 8

    it 'calculates working items for speed 9', ->
      assert.are.equal 25, CarsAssemble.working_items_per_minute 9

    it 'calculates working items for speed 10', ->
      assert.are.equal 28, CarsAssemble.working_items_per_minute 10

  describe '3. Classify the assembly line speed band', ->
    it 'returns idle for speed 0', ->
      assert.are.equal 'idle', CarsAssemble.speed_band 0

    it 'returns low for speeds 1 through 4', ->
      assert.are.equal 'low', CarsAssemble.speed_band 1
      assert.are.equal 'low', CarsAssemble.speed_band 4

    it 'returns medium for speeds 5 through 8', ->
      assert.are.equal 'medium', CarsAssemble.speed_band 5
      assert.are.equal 'medium', CarsAssemble.speed_band 6
      assert.are.equal 'medium', CarsAssemble.speed_band 8

    it 'returns high for speeds 9 and 10', ->
      assert.are.equal 'high', CarsAssemble.speed_band 9
      assert.are.equal 'high', CarsAssemble.speed_band 10

    it 'returns unknown for out-of-range speeds', ->
      assert.are.equal 'unknown', CarsAssemble.speed_band -1
      assert.are.equal 'unknown', CarsAssemble.speed_band 11
      assert.are.equal 'unknown', CarsAssemble.speed_band 12
