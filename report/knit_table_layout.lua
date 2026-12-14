-- Keep notebook tables readable in portrait PDF knits. Every column is
-- retained, with row keys repeated when a table needs multiple panels.
local MAX_COLUMNS = 6

local function flat_rows(rows, count)
  for _, row in ipairs(rows) do
    if #row.cells ~= count then return false end
    for _, cell in ipairs(row.cells) do
      if cell.col_span ~= 1 or cell.row_span ~= 1 then return false end
    end
  end
  return true
end

local function break_column_names(str)
  if not str.text:find("_", 1, true) then return nil end
  local output = pandoc.List()
  local start = 1
  for finish in str.text:gmatch("()_") do
    output:insert(pandoc.Str(str.text:sub(start, finish)))
    output:insert(pandoc.RawInline("latex", "\\allowbreak{}"))
    start = finish + 1
  end
  if start <= #str.text then output:insert(pandoc.Str(str.text:sub(start))) end
  return output
end

local function project_rows(rows, columns)
  local result = {}
  for _, row in ipairs(rows) do
    local cells = {}
    for _, i in ipairs(columns) do
      local cell = row.cells[i]
      cell.contents = cell.contents:map(function(block)
        return block:walk({Str = break_column_names})
      end)
      cells[#cells + 1] = cell
    end
    result[#result + 1] = pandoc.Row(cells, row.attr)
  end
  return result
end

local function column_weights(tbl, count)
  local weights = {}
  local function measure(rows)
    for _, row in ipairs(rows) do
      for i, cell in ipairs(row.cells) do
        local width = pandoc.text.len(pandoc.utils.stringify(cell.contents))
        weights[i] = math.max(weights[i] or 9, math.min(width, 32))
      end
    end
  end
  measure(tbl.head.rows)
  for _, body in ipairs(tbl.bodies) do
    measure(body.head)
    measure(body.body)
  end
  measure(tbl.foot.rows)
  for i = 1, count do weights[i] = weights[i] or 9 end
  return weights
end

local function key_count(tbl)
  local cells = tbl.head.rows[1] and tbl.head.rows[1].cells
  local pairs_of_keys = {rule = "step", grouping = "group", row = "name", model = "term"}
  if cells and cells[2] then
    local first = pandoc.utils.stringify(cells[1].contents)
    local second = pandoc.utils.stringify(cells[2].contents)
    if pairs_of_keys[first] == second then return 2 end
  end
  return 1
end

local function panel(tbl, columns, weights, number, total, keys)
  local total_weight = 0
  for _, i in ipairs(columns) do total_weight = total_weight + weights[i] end
  local specs = {}
  for _, i in ipairs(columns) do
    specs[#specs + 1] = {tbl.colspecs[i][1], 0.98 * weights[i] / total_weight}
  end
  local bodies = {}
  for _, body in ipairs(tbl.bodies) do
    bodies[#bodies + 1] = {
      attr = body.attr,
      head = project_rows(body.head, columns),
      body = project_rows(body.body, columns),
      row_head_columns = math.min(body.row_head_columns, keys)
    }
  end
  local caption = tbl.caption
  if total > 1 then
    local title = pandoc.utils.stringify(caption.long)
    local suffix = string.format("Column group %d of %d (row identifiers repeated).", number, total)
    caption = pandoc.Caption(title == "" and suffix or title .. " " .. suffix)
  end
  return pandoc.Table(
    caption, specs,
    pandoc.TableHead(project_rows(tbl.head.rows, columns), tbl.head.attr),
    bodies,
    pandoc.TableFoot(project_rows(tbl.foot.rows, columns), tbl.foot.attr),
    number == 1 and tbl.attr or pandoc.Attr()
  )
end

function Table(tbl)
  local count = #tbl.colspecs
  if not flat_rows(tbl.head.rows, count) or not flat_rows(tbl.foot.rows, count) then
    return nil
  end
  for _, body in ipairs(tbl.bodies) do
    if not flat_rows(body.head, count) or not flat_rows(body.body, count) then return nil end
  end

  local weights = column_weights(tbl, count)
  if count <= MAX_COLUMNS then
    local columns = {}
    for i = 1, count do columns[i] = i end
    return panel(tbl, columns, weights, 1, 1, count)
  end

  local keys = key_count(tbl)
  local data_per_panel = MAX_COLUMNS - keys
  local total = math.ceil((count - keys) / data_per_panel)
  local result = pandoc.List()
  for start = keys + 1, count, data_per_panel do
    local columns = {}
    for i = 1, keys do columns[#columns + 1] = i end
    for i = start, math.min(start + data_per_panel - 1, count) do
      columns[#columns + 1] = i
    end
    result:insert(panel(tbl, columns, weights, #result + 1, total, keys))
  end
  return result
end
