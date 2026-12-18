RequestBuilder = require "builder"

-- Task 1: Start a request
new_request = (method, url) ->
  with {:method, :url}
    .headers = {}
    .query = {}

-- Task 2: Prepare a JSON request
json_request = (url, payload) ->
  with new_request "POST", url
    .body = payload
    with .headers
      .accept = "application/json"
      ["content-type"] = "application/json"
    

-- Task 3: Add paging
paginate = (request, page, per_page) ->
  with request
    with .query
      .page = page
      .per_page = per_page

-- Task 4: Search
search_request = (term, page) ->
  req = with RequestBuilder "GET", "/search"
    \header "accept", "text/html"
    \param "q", term
    \param "page", page
  req\build!

-- Task 5: Log in
login_builder = (user) ->
  with RequestBuilder "POST", "/login"
    \param "user", user

{
  :new_request
  :json_request
  :paginate
  :search_request
  :login_builder
}
