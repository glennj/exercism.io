-- Define the six bird-watcher functions below and export them
-- in the module table returned at the bottom of this file.

-- 1. total_birds (takes birds_per_day; returns the total number of birds)
total_birds = (birds_per_day) ->
  sum = 0
  sum += day for day in *birds_per_day
  sum

-- 2. birds_in_week (takes birds_per_day, week; returns the total for that 1-based week)
birds_in_week = (birds_per_day, week) ->
  start_idx = week * 7 - 6
  stop_idx = math.min #birds_per_day, start_idx + 6
  sum = 0
  sum += day for day in *birds_per_day[start_idx, stop_idx]
  sum

-- 3. fix_bird_count_log (takes birds_per_day; increments odd-indexed days in place and returns birds_per_day)
fix_bird_count_log = (birds_per_day) ->
  for i = 1, #birds_per_day, 2
    birds_per_day[i] += 1
  birds_per_day

-- 4. has_day_without_birds (takes birds_per_day; returns true if any day has 0 birds, false otherwise)
has_day_without_birds = (birds_per_day) ->
  for day in *birds_per_day
    return true if day == 0 -- could use break with a tracking variable
  false

-- 5. busy_days (takes birds_per_day; returns the count of days with 5 or more birds)
busy_days = (birds_per_day) ->
  n = 0
  for day in *birds_per_day
    continue if day < 5
    n += 1
  n

-- 6. days_to_target (takes birds_per_day, target; returns how many days it takes to reach at least target birds)
days_to_target = (birds_per_day, target) ->
  return 0 if target <= 0
  
  running_total = 0
  day = 0
  while day < #birds_per_day and running_total < target
    day += 1
    running_total += birds_per_day[day]
  day

{
  :total_birds
  :birds_in_week
  :fix_bird_count_log
  :has_day_without_birds
  :busy_days
  :days_to_target
}
