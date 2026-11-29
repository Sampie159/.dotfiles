vim.api.nvim_create_autocmd("FileType", {
    callback = function(args)
        local ft = vim.bo[args.buf].filetype

        -- optionally skip some filetypes
        if ft == "" then
            return
        end

        if not pcall(vim.treesitter.start, args.buf, ft) then
            return
        end

        -- c/cpp keep cindent from their runtime indent scripts
        if vim.bo[args.buf].indentexpr == "" and not vim.bo[args.buf].cindent then
            vim.bo[args.buf].indentexpr = "v:lua.require'nvim-treesitter'.indentexpr()"
        end
    end,
})
