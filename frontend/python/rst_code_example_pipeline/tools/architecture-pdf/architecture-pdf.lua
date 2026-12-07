local widths = {
  ['Field|Input|Purpose'] = {0.29, 0.30, 0.41},
  ['Field|Meaning'] = {0.25, 0.75},
  ['Block|Files introduced by this block|Files available to this example|Requested action'] = {0.17, 0.28, 0.28, 0.27},
  ['Order|Eight-byte length prefix (hex)|Value appended|Value size (bytes)'] = {0.09, 0.25, 0.50, 0.16},
  ['Retained output before extraction|What extraction does'] = {0.42, 0.58},
  ['Code block|Directory still needed|Selected for writing?'] = {0.30, 0.48, 0.22},
  ['Situation|Result'] = {0.45, 0.55},
  ['Change|Effect on the cache key'] = {0.41, 0.59},
  ['Saved state for a document|What is known|What an incremental run does'] = {0.24, 0.38, 0.38},
  ['Family|Commands|Role'] = {0.17, 0.30, 0.53},
  ['Phase name|What the checking function does'] = {0.23, 0.77},
}

function Table(block)
  local headers = {}
  local header_row = block.head.rows[1]
  if header_row then
    for _, cell in ipairs(header_row.cells) do
      headers[#headers + 1] = pandoc.utils.stringify(cell.contents)
    end
  end
  local column_widths = widths[table.concat(headers, '|')]
  local columns = block.colspecs
  for i, column in ipairs(columns) do
    local width = column_widths and column_widths[i] or column[2] or 1 / #columns
    columns[i] = {column[1], width}
  end
  block.colspecs = columns
  return block
end

-- Give long identifiers, paths, and hashes break points without changing their text.
function Code(code)
  if #code.text <= 20 or code.text:find('%s') or code.text:find('[\128-\255]') then return end
  local pieces = {}
  local start = 1
  while start <= #code.text do
    local stop = math.min(start + 19, #code.text)
    if stop < #code.text then
      for i = stop, start + 5, -1 do
        if code.text:sub(i, i):match('[/._-]') then
          stop = i
          break
        end
      end
    end
    if #pieces > 0 then pieces[#pieces + 1] = pandoc.RawInline('latex', '\\allowbreak{}') end
    pieces[#pieces + 1] = pandoc.Code(code.text:sub(start, stop), code.attr)
    start = stop + 1
  end
  return pieces
end

function Para(para)
  local image = para.content[1]
  if #para.content ~= 1 or image.t ~= 'Image' then return end
  local diagram = image.src:match('^%./(architecture%-rendered%-%d+%.pdf)$')
  if not diagram then return end
  return pandoc.RawBlock('latex', '\\begin{center}\n'
    .. '\\adjustimage{max width=\\linewidth,max totalheight=.57\\textheight}{' .. diagram .. '}\n'
    .. '\\end{center}')
end

function CodeBlock(block)
  if block.classes:includes('mermaid') then
    error('Mermaid left a flowchart in the rendered Markdown')
  end
end
