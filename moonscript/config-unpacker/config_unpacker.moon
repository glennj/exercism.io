-- Task 1: Build a server URL
server_url = (server) ->
  -- Take the host, port, and secure fields out of `server`, apply the
  -- fallbacks, and return a "<scheme>://<host>:<port>" string.
  {:port, :host, :secure} = server
  port or= 80
  secure = true if secure == nil
  scheme = secure and "https" or "http"
  "#{scheme}://#{host}:#{port}"

-- Task 2: Plan the failover route
failover_route = ({first, second}) ->
  -- Take the first two names out of the `hosts` list and return
  -- a "<primary> -> <backup>" string.
  "#{first} -> #{second == nil and "none" or second}"

-- Task 3: Summarize the database settings
database_summary = (config) ->
  -- Reach into the nested tables of `config` and return
  -- a "<name>: <user>@<host> (first replica: <replica>)" string.
  {:name, database: {:host, credentials: {:user}, replicas: {first}}} = config
  ('%s: %s@%s (first replica: %s)')\format name, user, host, first

-- Task 4: Report a health check
health_report = (check) ->
  -- Call `check`, unpack both of its return values, and return
  -- a message saying whether the service is up or down.
  ok, {:service, :latency, :reason} = check!
  if ok
    "#{service} is up (#{latency} ms)"
  else
    "#{service} is down: #{reason}"
  

-- Task 5: Describe a connection
describe_connection = (name, {:host, :port} = {}, retries = 3) ->
  host or= "localhost"
  port or= 5432
  "#{name} -> #{host}:#{port} (retries: #{retries})"

{
  :server_url
  :failover_route
  :database_summary
  :health_report
  :describe_connection
}
