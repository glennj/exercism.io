tz = require "tz"

-- Task 1: Parse the appointment date
schedule = (text) ->
  year, month, day, hour, min, sec = text\match '^(%d+)-(%d+)-(%d+) (%d+):(%d+):(%d+)$'
  assert year, "invalid timestamp: '#{text}'"
  fields = {k, tonumber(v) for k, v in pairs {:year, :month, :day, :hour, :min, :sec}}
  tz.time fields, 'UTC'

-- Task 2: Check if an appointment has passed
has_passed = (timestamp, now) ->
  os.difftime(timestamp, now) < 0

-- Task 3: Check if an appointment is in the afternoon
is_afternoon = (timestamp) ->
  hour = tz.date('*t', timestamp, 'UTC').hour
  12 <= hour and hour < 18

-- Task 4: Describe the time and date of the appointment
describe = (timestamp) ->
  fmt = "You have an appointment on %A, %B %d, %Y at %H:%M."
  tz.date fmt, timestamp, 'UTC'

-- Task 5: Return the anniversary date, September 15 at midnight UTC, in the given year
anniversary = (year) ->
  fields = {:year, month: 9, day: 15, hour: 0}
  tz.time fields, 'UTC'

-- Task 6: Confirm in the client's time zone
confirmation = (timestamp, zone) ->
  _, _, short_name = tz.info timestamp, zone
  fmt = "Your appointment is on %A, %B %d, %Y at %H:%M #{short_name}."
  tz.date fmt, timestamp, zone

-- Task 7: Reschedule by days
reschedule = (timestamp, zone, days) ->
  fields = tz.date '*t', timestamp, zone
  fields.day += days
  tz.time fields, zone

{
  :schedule
  :has_passed
  :is_afternoon
  :describe
  :anniversary
  :confirmation
  :reschedule
}
