-- Multiply every player's score in `scores` by `factor` and return a new table.
apply_multiplier = (scores, factor) ->
  {player, score * factor for player, score in pairs scores}

-- Return a new table with only players whose score is at least `min_score`.
top_scorers = (scores, min_score) ->
  {player, score for player, score in pairs scores when score >= min_score}

-- Index the `players` sequence into a lookup table mapping each name to `true`.
index_players = (players) ->
  {player, true for player in *players}

-- Return a new table adding `bonus` to the score of each player in `eligible_players`.
award_bonuses = (scores, eligible_players, bonus) ->
  eligible = index_players eligible_players
  bonus_amt = (player) -> if eligible[player] then bonus else 0
  {player, score + bonus_amt(player) for player, score in pairs scores}

-- Invert `player_badges` so each badge name maps to its player name.
invert_badges = (player_badges) ->
  {badge, player for player, badge in pairs player_badges}

{
  :apply_multiplier
  :top_scorers
  :index_players
  :award_bonuses
  :invert_badges
}
