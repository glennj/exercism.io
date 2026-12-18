bonus_board = require 'bonus_board'

describe 'bonus-board', ->
  describe '1. Apply a score multiplier', ->
    it 'multiplies every player score by factor', ->
      scores = {alice: 10, bob: 25, carol: 0}
      assert.are.same {alice: 30, bob: 75, carol: 0}, bonus_board.apply_multiplier scores, 3

    it 'handles zero and fractional factors', ->
      scores = {alice: 10, bob: 25}
      assert.are.same {alice: 0, bob: 0}, bonus_board.apply_multiplier scores, 0
      assert.are.same {alice: 5, bob: 12.5}, bonus_board.apply_multiplier scores, 0.5

    it 'does not mutate the original scores table', ->
      scores = {alice: 10, bob: 25}
      bonus_board.apply_multiplier scores, 2
      assert.are.same {alice: 10, bob: 25}, scores

    it 'returns an empty table when scores is empty', ->
      assert.are.same {}, bonus_board.apply_multiplier {}, 5

  describe '2. Filter top scorers', ->
    it 'keeps only players with score at least min_score', ->
      scores = {alice: 92, bob: 58, carol: 85, dave: 70}
      assert.are.same {alice: 92, carol: 85, dave: 70}, bonus_board.top_scorers scores, 70

    it 'returns an empty table when no player meets min_score', ->
      scores = {alice: 40, bob: 55}
      assert.are.same {}, bonus_board.top_scorers scores, 70

    it 'returns an empty table when scores is empty', ->
      assert.are.same {}, bonus_board.top_scorers {}, 50

    it 'does not mutate the original scores table', ->
      scores = {alice: 92, bob: 58}
      bonus_board.top_scorers scores, 70
      assert.are.same {alice: 92, bob: 58}, scores

  describe '3. Index eligible players into a lookup table', ->
    it 'maps each player name in the sequence to true', ->
      assert.are.same {alice: true, carol: true, eve: true}, bonus_board.index_players {'alice', 'carol', 'eve'}

    it 'returns an empty table for an empty sequence', ->
      assert.are.same {}, bonus_board.index_players {}

  describe '4. Award bonuses to eligible players', ->
    it 'adds bonus only to players listed in eligible_players', ->
      scores = {alice: 100, bob: 80, carol: 90}
      assert.are.same {alice: 115, bob: 80, carol: 105}, bonus_board.award_bonuses scores, {'alice', 'carol'}, 15

    it 'ignores eligible names not present in scores', ->
      scores = {alice: 100, bob: 80}
      assert.are.same {alice: 110, bob: 80}, bonus_board.award_bonuses scores, {'alice', 'zoe'}, 10

    it 'leaves all scores unchanged when eligible_players is empty', ->
      scores = {alice: 100, bob: 80}
      assert.are.same {alice: 100, bob: 80}, bonus_board.award_bonuses scores, {}, 25

    it 'returns an empty table when scores is empty', ->
      assert.are.same {}, bonus_board.award_bonuses {}, {'alice'}, 15

    it 'applies bonus only once when eligible_players contains duplicates', ->
      scores = {alice: 100, bob: 80}
      assert.are.same {alice: 115, bob: 80}, bonus_board.award_bonuses scores, {'alice', 'alice'}, 15

    it 'does not mutate the original scores table', ->
      scores = {alice: 100, bob: 80}
      bonus_board.award_bonuses scores, {'alice'}, 10
      assert.are.same {alice: 100, bob: 80}, scores

  describe '5. Invert a player-to-badge mapping', ->
    it 'swaps player keys and badge values', ->
      badges = {alice: 'gold', bob: 'silver', carol: 'bronze'}
      assert.are.same {gold: 'alice', silver: 'bob', bronze: 'carol'}, bonus_board.invert_badges badges

    it 'returns an empty table when player_badges is empty', ->
      assert.are.same {}, bonus_board.invert_badges {}

    it 'does not mutate the original player_badges table', ->
      badges = {alice: 'gold', bob: 'silver'}
      bonus_board.invert_badges badges
      assert.are.same {alice: 'gold', bob: 'silver'}, badges
