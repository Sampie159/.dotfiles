-- Main plugins

require('core.plugin_config.harpoon_config')
require('core.plugin_config.cmp_config')
require('core.plugin_config.telescope_config')
require('core.plugin_config.treesitter_config')
require('core.plugin_config.lsp_config')
require('core.plugin_config.luasnip_config')
require('core.plugin_config.lualine_config')

if vim.g.neovide then
    vim.o.guifont = "Monaspace Xenon NF:h11"
end

vim.o.background = "dark"
vim.g.everforest_background = "hard"
-- Terminal only: match terminal bg to colorscheme, keep nvim bg transparent
if not vim.g.neovide then
    local function term_send(seq)
        if vim.env.TMUX then seq = "\027Ptmux;" .. seq:gsub("\027", "\027\027") .. "\027\\" end
        vim.api.nvim_ui_send(seq)
    end
    vim.api.nvim_create_autocmd("ColorScheme", {
        callback = function()
            local bg = vim.api.nvim_get_hl(0, { name = "Normal" }).bg
            if bg then term_send(string.format("\027]11;#%06x\007", bg)) end
            for _, group in ipairs({ "Normal", "NormalNC", "SignColumn", "EndOfBuffer" }) do
                vim.api.nvim_set_hl(0, group, vim.tbl_extend("force", vim.api.nvim_get_hl(0, { name = group }), { bg = "NONE" }))
            end
        end,
    })
    vim.api.nvim_create_autocmd("VimLeavePre", {
        callback = function() term_send("\027]111\007") end,
    })
end
vim.cmd.colorscheme("jellybeans")

-- I got tired of creating separate files for each plugin configuration, so I'll
-- just put them all here. I'll try to keep it organized, though.

-- Git stuff
-- Neogit
require('neogit').setup {}
vim.keymap.set("n", "<leader>gn", "<cmd>Neogit<CR>")

-- Lazygit
vim.keymap.set("n", "<leader>gl", "<CMD>LazyGit<CR>")

-- nvim-spectre
vim.keymap.set('n', '<leader>S', '<cmd>lua require("spectre").toggle()<CR>', {
    desc = "Toggle Spectre"
})
vim.keymap.set('n', '<leader>sw', '<cmd>lua require("spectre").open_visual({select_word=true})<CR>', {
    desc = "Search current word"
})
vim.keymap.set('v', '<leader>sw', '<esc><cmd>lua require("spectre").open_visual()<CR>', {
    desc = "Search current word"
})
vim.keymap.set('n', '<leader>sp', '<cmd>lua require("spectre").open_file_search({select_word=true})<CR>', {
    desc = "Search on current file"
})

require('todo-comments').setup {
    keywords = {
        TODO = { 
            color = "#ff0000",
            alt = {
                'ToDo',
            },
        },
        HACK = {
            color = "#ff6600",
            alt = {
                'Hack',
            },
        },
        NOTE = {
            color = "#008000",
            alt = {
                'Note',
            },
        },
        FIXME = {
            color = "#f06292",
            alt = {
                'FixMe',
                'Fix',
            },
        },
        WARN = { 
            color = "#ffff00",
            alt = {
                'Warn',
            },
        },
        nocheckin = {
            color = "#ff00ff",
        },
    },
    highlight = {
        pattern = [[\@*(KEYWORDS|keywords)\s*(\([^\)]*\))?:]],
    },
}

-- Gruvboxes configs
vim.g.gruvbox_material_background = 'hard'
vim.g.gruvbox_material_foreground = 'mix'
vim.g.gruvbox_baby_background_color = 'dark'

-- Catppuccin config
require("catppuccin").setup {
  color_overrides = {
    mocha = {
      base = "#000000"
    }
  }
}
