bird_watcher = require 'bird_watcher'

describe 'bird-watcher', ->
  describe '1. Calculate the total number of visiting birds', ->
    it 'calculates the total birds for a single day', ->
      assert.are.equal 5, bird_watcher.total_birds {5}

    it 'calculates the total birds for six days', ->
      assert.are.equal 19, bird_watcher.total_birds {2, 5, 0, 7, 4, 1}

    it 'calculates the total birds for multiple weeks', ->
      assert.are.equal 35, bird_watcher.total_birds {2, 5, 0, 7, 4, 1, 3, 0, 2, 5, 0, 1, 3, 2}

    it 'returns 0 for an empty log', ->
      assert.are.equal 0, bird_watcher.total_birds {}

  describe '2. Calculate the number of visiting birds in a specific week', ->
    it 'calculates the total birds in week 1', ->
      log = {2, 5, 0, 7, 4, 1, 3, 0, 2, 5, 0, 1, 3, 2}
      assert.are.equal 22, bird_watcher.birds_in_week log, 1

    it 'calculates the total birds in week 2', ->
      log = {2, 5, 0, 7, 4, 1, 3, 0, 2, 5, 0, 1, 3, 2}
      assert.are.equal 13, bird_watcher.birds_in_week log, 2

    it 'calculates the total birds in a middle week', ->
      log = {1, 2, 3, 4, 5, 6, 7, 0, 0, 1, 1, 2, 2, 3, 4, 5, 6, 7, 8, 9, 10}
      assert.are.equal 49, bird_watcher.birds_in_week log, 3

    it 'handles a partial week at the end of the log', ->
      log = {2, 5, 0, 7, 4, 1, 3, 1, 2}
      assert.are.equal 3, bird_watcher.birds_in_week log, 2

    it 'returns 0 when the requested week is past the end of the log', ->
      assert.are.equal 0, bird_watcher.birds_in_week {2, 5}, 2

  describe '3. Fix a counting mistake', ->
    it 'increments every odd-indexed day in place', ->
      log = {2, 5, 0, 7, 4, 1}
      result = bird_watcher.fix_bird_count_log log
      assert.are.same {3, 5, 1, 7, 5, 1}, result
      assert.are.same {3, 5, 1, 7, 5, 1}, log

    it 'handles an odd-length log', ->
      log = {1, 2, 3}
      assert.are.same {2, 2, 4}, bird_watcher.fix_bird_count_log log

    it 'handles an empty log', ->
      assert.are.same {}, bird_watcher.fix_bird_count_log {}

  describe '4. Check if there was a day with no visiting birds', ->
    it 'returns true when at least one day has 0 birds', ->
      assert.is_true bird_watcher.has_day_without_birds {2, 5, 0, 7, 4, 1}

    it 'returns false when every day has at least 1 bird', ->
      assert.is_false bird_watcher.has_day_without_birds {2, 5, 1, 7, 4, 1}

    it 'returns false for an empty log', ->
      assert.is_false bird_watcher.has_day_without_birds {}

  describe '5. Count the number of busy days', ->
    it 'counts days with 5 or more birds', ->
      assert.are.equal 3, bird_watcher.busy_days {2, 5, 0, 7, 4, 1, 8}

    it 'returns 0 when no day has 5 or more birds', ->
      assert.are.equal 0, bird_watcher.busy_days {1, 2, 3, 4, 0}

    it 'returns 0 for an empty log', ->
      assert.are.equal 0, bird_watcher.busy_days {}

  describe '6. Count days needed to reach a target', ->
    it 'counts days until cumulative birds reach the target', ->
      assert.are.equal 3, bird_watcher.days_to_target {2, 5, 4, 7, 1}, 10

    it 'counts exact boundary match', ->
      assert.are.equal 2, bird_watcher.days_to_target {3, 4, 5}, 7

    it 'returns 0 when target is 0 or less', ->
      assert.are.equal 0, bird_watcher.days_to_target {2, 5, 4}, 0

    it 'returns 0 when target is negative', ->
      assert.are.equal 0, bird_watcher.days_to_target {2, 5, 4}, -3

    it 'returns 0 for an empty log', ->
      assert.are.equal 0, bird_watcher.days_to_target {}, 5

    it 'returns the total number of days when target is never reached', ->
      assert.are.equal 3, bird_watcher.days_to_target {2, 3, 4}, 20
