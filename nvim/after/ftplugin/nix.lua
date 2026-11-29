-- Nix indenting that follows nixfmt. Line based, so it also works on half-typed code
-- where treesitter only sees ERROR nodes.
vim.bo.shiftwidth = 2

-- Reduce each line to its code: strings become S, comments go, '' strings open as << and close as >>.
-- ponytail: no /* */ comments and no nested quotes inside "${...}", add when a real file needs them
local function scan(lines)
    local out, in_str, open_line = {}, false, nil
    for lnum, line in ipairs(lines) do
        local info = { in_str = in_str, open_line = open_line }
        local code, i = {}, 1
        while i <= #line do
            local c, two = line:sub(i, i), line:sub(i, i + 1)
            if in_str then
                local s = line:find("''", i, true)
                if not s then break end
                local esc = line:sub(s + 2, s + 2)
                if esc == "'" or esc == '$' then
                    i = s + 3
                elseif esc == '\\' then
                    i = s + 4
                else
                    code[#code + 1] = '>>'
                    in_str, open_line, i = false, nil, s + 2
                end
            elseif two == "''" then
                code[#code + 1] = '<<'
                in_str, open_line, i = true, lnum, i + 2
            elseif c == '"' then
                local j = i + 1
                while j <= #line and line:sub(j, j) ~= '"' do
                    j = j + (line:sub(j, j) == '\\' and 2 or 1)
                end
                code[#code + 1] = 'S'
                i = j + 1
            elseif c == '#' then
                break
            else
                code[#code + 1] = c
                i = i + 1
            end
        end
        info.code = vim.trim(table.concat(code))
        out[lnum] = info
    end
    return out
end

local openers = { ['{'] = 1, ['['] = 1, ['('] = 1, ['<<'] = 1, let = 1 }
local closers = { ['}'] = 1, [']'] = 1, [')'] = 1, ['>>'] = 1, ['in'] = 1 }

-- Brackets on a line as a list, `let`/`in` included, in order.
local function brackets(code)
    local out, i = {}, 1
    while i <= #code do
        local two = code:sub(i, i + 1)
        if two == '<<' or two == '>>' then
            out[#out + 1], i = two, i + 2
        else
            local w = code:match('^[%a_][%w_\'%-]*', i)
            if w then
                if w == 'let' or w == 'in' then out[#out + 1] = w end
                i = i + #w
            else
                local c = code:sub(i, i)
                if openers[c] or closers[c] then out[#out + 1] = c end
                i = i + 1
            end
        end
    end
    return out
end

local function starts_closer(code)
    return code:match('^[%]})]') or code:match('^>>') or code:match('^in%f[^%w_]')
end

local function is_binding(code)
    return code:match('^[%w_%.%-%${}S\']+%s*=[^=]') or code:match('^[%w_%.%-%${}S\']+%s*=$')
        or code:match('^inherit%f[^%w_]')
end

local function is_prefix_stmt(code)
    return code:match('^with%f[^%w_]') or code:match('^assert%f[^%w_]')
end

-- Indent of the binding (or other statement) that ends with the `;` on line p.
local function stmt_indent(info, p)
    local depth = 0
    for q = p, 1, -1 do
        local code = info[q].code
        if q ~= p and depth == 0 and code:match(';$') and not is_prefix_stmt(code) then
            for n = q + 1, p do
                if info[n].code ~= '' then return vim.fn.indent(n) end
            end
        end
        local b = brackets(code)
        for k = #b, 1, -1 do
            depth = depth + (closers[b[k]] and 1 or -1)
            if depth < 0 then return vim.fn.indent(q) + vim.fn.shiftwidth() end
        end
        if depth == 0 and is_binding(code) then return vim.fn.indent(q) end
    end
    return 0
end

local function prev_code(info, lnum)
    for p = lnum - 1, 1, -1 do
        if info[p].code ~= '' then return p end
    end
end

function _G.nix_indent(lnum)
    lnum = lnum or vim.v.lnum
    local sw = vim.fn.shiftwidth()
    local info = scan(vim.api.nvim_buf_get_lines(0, 0, lnum, false))
    local cur = info[lnum]

    if cur.in_str then
        local text = vim.fn.getline(lnum)
        if text:match("^%s*''") and not text:match("^%s*'''") and not text:match("^%s*''[$\\]") then
            return vim.fn.indent(cur.open_line)
        end
        if vim.fn.prevnonblank(lnum - 1) == cur.open_line then
            return vim.fn.indent(cur.open_line) + sw
        end
        return -1
    end

    local p = prev_code(info, lnum)
    if not p then return 0 end
    local pc, pi = info[p].code, vim.fn.indent(p)

    -- what is left of p after its leading closers, which already dedented p itself
    local rest = pc
    while starts_closer(rest) do
        rest = vim.trim(rest:gsub('^in', '', 1):gsub('^>>', '', 1):gsub('^[%]})]', '', 1))
    end
    local net = 0
    for _, b in ipairs(brackets(rest)) do net = net + (openers[b] and 1 or -1) end

    local base
    if pc:match(';$') and not is_prefix_stmt(pc) then
        base = stmt_indent(info, p)
    elseif net > 0 or pc:match('=$') or pc:match('%f[%w_]then$') or pc:match('%f[%w_]else$')
        or pc:match('^if$') then
        base = pi + sw
    else
        -- `x =\n  f\n    arg`: arguments of a call that starts a binding value go one deeper
        local pp = prev_code(info, p)
        if pp and info[pp].code:match('=$') and pc:match('[%w_\'%.%-]$') and not starts_closer(pc) then
            base = pi + sw
        else
            base = pi
        end
    end

    local cc = cur.code
    if starts_closer(cc) or cc:match('^then%f[^%w_]') or cc:match('^else%f[^%w_]') then
        base = base - sw
    end
    return math.max(base, 0)
end

vim.bo.indentexpr = 'v:lua.nix_indent()'
vim.bo.indentkeys = '0{,0},0),0],!^F,o,O,e,*<CR>'
