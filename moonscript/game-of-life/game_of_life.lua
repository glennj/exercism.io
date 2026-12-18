return {
  tick = function(matrix)
    if not next(matrix) then
      return { }
    end
    local width = #matrix[1]
    local height = #matrix
    local result
    do
      local _accum_0 = { }
      local _len_0 = 1
      for _ = 1, height do
        do
          local _accum_1 = { }
          local _len_1 = 1
          for _ = 1, width do
            _accum_1[_len_1] = 0
            _len_1 = _len_1 + 1
          end
          _accum_0[_len_0] = _accum_1
        end
        _len_0 = _len_0 + 1
      end
      result = _accum_0
    end
    local neighbourIndices
    neighbourIndices = function(i, j)
      local ns
      do
        local _accum_0 = { }
        local _len_0 = 1
        for di = -1, 1 do
          for dj = -1, 1 do
            if not (di == 0 and dj == 0) then
              _accum_0[_len_0] = {
                x = i + di,
                y = j + dj
              }
              _len_0 = _len_0 + 1
            end
          end
        end
        ns = _accum_0
      end
      local _accum_0 = { }
      local _len_0 = 1
      for _index_0 = 1, #ns do
        local n = ns[_index_0]
        if n.x >= 1 and n.x <= width and n.y >= 1 and n.y <= height then
          _accum_0[_len_0] = n
          _len_0 = _len_0 + 1
        end
      end
      return _accum_0
    end
    for x = 1, height do
      for y = 1, width do
        if matrix[x][y] == 1 then
          local _list_0 = neighbourIndices(x, y)
          for _index_0 = 1, #_list_0 do
            local n = _list_0[_index_0]
            local _update_0, _update_1 = n.x, n.y
            result[_update_0][_update_1] = result[_update_0][_update_1] + 1
          end
        end
      end
    end
    for x = 1, height do
      for y = 1, width do
        local _exp_0 = result[x][y]
        if 3 == _exp_0 then
          result[x][y] = 1
        elseif 2 == _exp_0 then
          result[x][y] = matrix[x][y]
        else
          result[x][y] = 0
        end
      end
    end
    return result
  end
}
