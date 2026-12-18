-- Define the three Cars, Assemble! functions below and export them
-- in the module table returned at the bottom of this file.

CARS_PER_HOUR = 221

-- 1. production_rate_per_hour (takes speed)
production_rate_per_hour = (speed) ->
  success_rate = switch speed
    when 0 then 0.0
    when 1, 2, 3, 4 then 1.0
    when 5, 6, 7, 8 then 0.9
    else 0.77

  CARS_PER_HOUR * speed * success_rate

-- 2. working_items_per_minute (takes speed)
working_items_per_minute = (speed) ->
  math.floor production_rate_per_hour(speed) / 60

-- 3. speed_band (takes speed)
speed_band = (speed) ->
  band = "unknown"
  band = "idle"   if speed == 0
  band = "low"    if 1 <= speed and speed <= 4
  band = "medium" if 5 <= speed and speed <= 8
  band = "high"   if 9 <= speed and speed <= 10
  band

{
  :production_rate_per_hour
  :working_items_per_minute
  :speed_band
}
