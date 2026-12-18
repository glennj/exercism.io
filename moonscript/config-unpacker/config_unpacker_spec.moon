ConfigUnpacker = require 'config_unpacker'

describe 'config-unpacker', ->
  describe '1. Build a server URL', ->
    it 'uses every field that is given', ->
      result = ConfigUnpacker.server_url {host: 'example.com', port: 8443, secure: true}
      assert.are.equal 'https://example.com:8443', result

    it 'uses http when secure is false', ->
      result = ConfigUnpacker.server_url {host: 'example.com', port: 8080, secure: false}
      assert.are.equal 'http://example.com:8080', result

    it 'defaults the port to 80', ->
      result = ConfigUnpacker.server_url {host: 'intranet', secure: false}
      assert.are.equal 'http://intranet:80', result

    it 'treats a missing secure field as true', ->
      result = ConfigUnpacker.server_url {host: 'example.com'}
      assert.are.equal 'https://example.com:80', result

  describe '2. Plan the failover route', ->
    it 'names the primary and backup hosts', ->
      assert.are.equal 'alpha -> beta', ConfigUnpacker.failover_route {'alpha', 'beta'}

    it 'ignores any further hosts', ->
      result = ConfigUnpacker.failover_route {'east', 'west', 'north', 'south'}
      assert.are.equal 'east -> west', result

    it 'uses none when there is no backup', ->
      assert.are.equal 'solo -> none', ConfigUnpacker.failover_route {'solo'}

  describe '3. Summarize the database settings', ->
    it 'summarizes the nested settings', ->
      config = {
        name: 'billing'
        database: {
          host: 'db.internal'
          credentials: {user: 'admin', password: 'secret'}
          replicas: {'db-2', 'db-3'}
        }
      }
      expected = 'billing: admin@db.internal (first replica: db-2)'
      assert.are.equal expected, ConfigUnpacker.database_summary config

    it 'works with a different configuration', ->
      config = {
        name: 'search'
        database: {
          host: '10.0.0.7'
          credentials: {user: 'reader', password: 'hunter2'}
          replicas: {'mirror'}
        }
      }
      expected = 'search: reader@10.0.0.7 (first replica: mirror)'
      assert.are.equal expected, ConfigUnpacker.database_summary config

  describe '4. Report a health check', ->
    it 'reports a passing check with its latency', ->
      check = -> true, {service: 'api', latency: 12}
      assert.are.equal 'api is up (12 ms)', ConfigUnpacker.health_report check

    it 'reports a failing check with its reason', ->
      check = -> false, {service: 'db', reason: 'timeout'}
      assert.are.equal 'db is down: timeout', ConfigUnpacker.health_report check

    it 'calls the check only once', ->
      calls = 0
      check = ->
        calls += 1
        true, {service: 'cache', latency: 3}
      ConfigUnpacker.health_report check
      assert.are.equal 1, calls

  describe '5. Describe a connection', ->
    it 'uses every value that is given', ->
      result = ConfigUnpacker.describe_connection 'orders', {host: 'db.internal', port: 6000}, 5
      assert.are.equal 'orders -> db.internal:6000 (retries: 5)', result

    it 'defaults the host', ->
      result = ConfigUnpacker.describe_connection 'orders', {port: 6000}, 1
      assert.are.equal 'orders -> localhost:6000 (retries: 1)', result

    it 'defaults the port', ->
      result = ConfigUnpacker.describe_connection 'users', {host: 'db.internal'}, 0
      assert.are.equal 'users -> db.internal:5432 (retries: 0)', result

    it 'defaults the retries', ->
      result = ConfigUnpacker.describe_connection 'users', {host: 'db', port: 1}
      assert.are.equal 'users -> db:1 (retries: 3)', result

    it 'works without any options', ->
      result = ConfigUnpacker.describe_connection 'orders'
      assert.are.equal 'orders -> localhost:5432 (retries: 3)', result

    it 'accepts nil options with a retry count', ->
      result = ConfigUnpacker.describe_connection 'orders', nil, 7
      assert.are.equal 'orders -> localhost:5432 (retries: 7)', result
