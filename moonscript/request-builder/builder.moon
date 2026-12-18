-- This class is provided, and you do not need to change it.
-- The methods `header` and `param` do not return the builder.
class RequestBuilder
  new: (@method, @url) =>
    @headers = {}
    @query = {}

  header: (name, value) =>
    @headers[name] = value

  param: (name, value) =>
    @query[name] = value

  build: =>
    {method: @method, url: @url, headers: @headers, query: @query}
