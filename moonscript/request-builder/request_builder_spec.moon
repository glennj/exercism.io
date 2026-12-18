Requests = require 'request_builder'

describe 'request-builder', ->
  describe '1. Start a request', ->
    it 'sets the method and the url', ->
      request = Requests.new_request 'GET', '/home'
      assert.are.equal 'GET', request.method
      assert.are.equal '/home', request.url

    it 'starts with empty headers and query', ->
      request = Requests.new_request 'GET', '/home'
      assert.are.same {}, request.headers
      assert.are.same {}, request.query

    it 'has exactly the four fields', ->
      request = Requests.new_request 'DELETE', '/items/1'
      assert.are.equal 'nil', type getmetatable request
      assert.are.same {method: 'DELETE', url: '/items/1', headers: {}, query: {}}, request

    it 'does not share the tables between requests', ->
      first = Requests.new_request 'GET', '/a'
      second = Requests.new_request 'GET', '/b'
      first.headers.accept = 'x'
      assert.is_nil second.headers.accept

  describe '2. Prepare a JSON request', ->
    it 'uses the method POST and the url', ->
      request = Requests.json_request '/items', '{}'
      assert.are.equal 'nil', type getmetatable request
      assert.are.equal 'POST', request.method
      assert.are.equal '/items', request.url

    it 'sets the body', ->
      request = Requests.json_request '/items', '{"name": "pen"}'
      assert.are.equal '{"name": "pen"}', request.body

    it 'sets the content-type header', ->
      request = Requests.json_request '/items', '{}'
      assert.are.equal 'application/json', request.headers['content-type']

    it 'sets the accept header', ->
      request = Requests.json_request '/items', '{}'
      assert.are.equal 'application/json', request.headers.accept

    it 'has nothing else in the headers', ->
      request = Requests.json_request '/items', '{}'
      assert.are.same {['content-type']: 'application/json', accept: 'application/json'}, request.headers

    it 'has an empty query', ->
      request = Requests.json_request '/items', '{}'
      assert.are.same {}, request.query

    it 'does not share the headers between requests', ->
      first = Requests.json_request '/a', '{}'
      second = Requests.json_request '/b', '{}'
      first.headers.accept = 'x'
      assert.are.equal 'application/json', second.headers.accept

  describe '3. Add paging', ->
    it 'sets the query parameters', ->
      request = Requests.new_request 'GET', '/items'
      Requests.paginate request, 2, 50
      assert.are.equal 2, request.query.page
      assert.are.equal 50, request.query.per_page

    it 'returns the request it was given', ->
      request = Requests.new_request 'GET', '/items'
      result = Requests.paginate request, 1, 10
      assert.are.equal request, result
      assert.are.equal 'nil', type getmetatable result

    it 'keeps the other fields', ->
      request = Requests.new_request 'GET', '/items'
      request.query.sort = 'name'
      Requests.paginate request, 3, 20
      assert.are.same {sort: 'name', page: 3, per_page: 20}, request.query
      assert.are.equal 'GET', request.method
      assert.are.equal '/items', request.url

  describe '4. Search', ->
    it 'makes a GET request for the search url', ->
      request = Requests.search_request 'moon', 3
      assert.are.equal 'GET', request.method
      assert.are.equal '/search', request.url

    it 'sets the query parameters', ->
      request = Requests.search_request 'moon', 3
      assert.are.same {q: 'moon', page: 3}, request.query

    it 'sets the accept header', ->
      request = Requests.search_request 'moon', 3
      assert.are.same {accept: 'text/html'}, request.headers

    it 'does not share state between searches', ->
      first = Requests.search_request 'a', 1
      Requests.search_request 'b', 2
      assert.are.equal 'a', first.query.q

    it 'returns the finished request, not the builder', ->
      request = Requests.search_request 'lua', 1
      assert.are.equal 'nil', type getmetatable request
      assert.are.equal 'lua', request.query.q

  describe '5. Log in', ->
    RequestBuilder = require 'builder'

    it 'returns a builder', ->
      builder = Requests.login_builder 'ada'
      assert.is_table builder.__class
      assert.are.equal 'RequestBuilder', builder.__class.__name
      assert.are.equal RequestBuilder, builder.__class

    it 'returns a new builder each time', ->
      first = Requests.login_builder 'ada'
      second = Requests.login_builder 'bob'
      assert.are_not.equal first, second
      assert.are.equal 'ada', first\build!.query.user

    it 'builds a POST request for the login url', ->
      request = Requests.login_builder('ada')\build!
      assert.are.equal 'POST', request.method
      assert.are.equal '/login', request.url

    it 'sets the user parameter', ->
      request = Requests.login_builder('ada')\build!
      assert.are.same {user: 'ada'}, request.query

    it 'can be extended before it is built', ->
      builder = Requests.login_builder 'ada'
      builder\header 'x-client', 'cli'
      builder\param 'remember', true
      request = builder\build!
      assert.are.equal 'cli', request.headers['x-client']
      assert.are.same {user: 'ada', remember: true}, request.query
