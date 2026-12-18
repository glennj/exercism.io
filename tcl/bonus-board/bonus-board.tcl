# Implement the procedures for Bonus Board below.
#
# Practice iterating over a dictionary with `dict for` (including `continue`
# and `break`), building a new dictionary with `dict map`, and keeping only
# some pairs with `dict filter`.

# 1. formatBoard board
#    Return a list of "player: score" strings in the board's insertion order.
proc formatBoard {board} {
    if 0 {
        set strings [list]
        dict map {player score} $board {lappend strings "$player: $score"}
        return $strings
    }
    
    # or, dicts are valid lists
    lmap {player score} $board {string cat "$player: $score"}
}

# 2. applyMondayBonus board
#    Return a new score board with 100 added to every player's score.
proc applyMondayBonus {board} {
    dict map {player score} $board {incr score 100}
}

# 3. activePlayers board
#    Return a list of the names of players whose score is not 0, in insertion
#    order.
proc activePlayers {board} {
    dict keys [dict filter $board script {player score} {expr {$score != 0}}]
}

# 4. firstPlayerBelow board minimum
#    Return the name of the first player (in insertion order) whose score is
#    below minimum, or an empty string if there is no such player.
proc firstPlayerBelow {board minimum} {
    dict for {player score} $board {
        if {$score >= $minimum} then continue
        return $player
    }
    return
}

# 5. topPlayers board minimum
#    Return a new board containing only the players whose score is at least
#    minimum.
proc topPlayers {board minimum} {
    dict filter $board script {player score} {expr {$score >= $minimum}}
}
