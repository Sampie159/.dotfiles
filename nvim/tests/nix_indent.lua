-- Run from the dotfiles root: nvim --headless -u NONE -l nvim/tests/nix_indent.lua
-- Types nixfmt-formatted code without indentation, then reindents it with =, and expects nixfmt's layout both ways.
vim.opt.runtimepath:prepend(vim.fn.getcwd() .. '/nvim')
vim.opt.runtimepath:append(vim.fn.getcwd() .. '/nvim/after')

local expected = {
    '{',
    '  lib,',
    '  pkgs,',
    '  ...',
    '}:',
    'let',
    '  fromInput =',
    '    epkgs: name:',
    '    epkgs.trivialBuild {',
    '      pname = name;',
    '      src = inputs.${name};',
    '    };',
    'in',
    '{',
    '  plugins =',
    '    with pkgs.vimPlugins;',
    '    [',
    '      baleia-nvim',
    '    ]',
    '    ++ fromInputs;',
    '',
    '  xdg.configFile =',
    '    lib.genAttrs',
    '      [',
    '        "emacs/init.el"',
    '      ]',
    '      (path: {',
    '        source = link path;',
    '      });',
    '  x =',
    '    if a then',
    '      b',
    '    else',
    '      c;',
    "  script = ''",
    '    echo "{"',
    "  '';",
    '}',
}

local function check(name, got)
    for i, line in ipairs(expected) do
        assert(got[i] == line, ('%s line %d: expected %q, got %q'):format(name, i, line, got[i]))
    end
end

vim.cmd.edit(vim.fn.tempname() .. '.nix')
vim.bo.filetype = 'nix'
vim.bo.expandtab = true
vim.cmd.runtime('after/ftplugin/nix.lua')

local typed = {}
for i, line in ipairs(expected) do typed[i] = vim.trim(line) end
vim.api.nvim_feedkeys(vim.api.nvim_replace_termcodes('i' .. table.concat(typed, '\r') .. '<Esc>', true, false, true),
    'xt', false)
check('typed', vim.api.nvim_buf_get_lines(0, 0, -1, false))

vim.api.nvim_buf_set_lines(0, 0, -1, false, typed)
vim.cmd('normal! gg=G')
check('reindent', vim.api.nvim_buf_get_lines(0, 0, -1, false))
print('nix_indent: ok')
