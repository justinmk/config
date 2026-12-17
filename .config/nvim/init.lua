vim.cmd[[

let g:did_install_default_menus = 1  " avoid stupid menu.vim (saves ~100ms)
let g:loaded_netrwPlugin = 0  " Disable netrw. 🚮

"==============================================================================
" general settings / options
"==============================================================================
set updatecount=0 " i've fucking had it with swapfiles.
set sessionoptions-=blank
set exrc
set scrolloff=2
set fillchars+=msgsep:‾,eob:·
set inccommand=split
set winborder=rounded
set pumborder=rounded
"set cmdheight=0

" https://github.com/neovim/neovim/issues/3463#issuecomment-148757691
" autocmd CursorHold,FocusGained,FocusLost * silent! rshada|silent! wshada

set shada^=r/tmp/,r/private/,rzipfile:,rterm:,rhealth:
set jumpoptions+=view
set tabclose=uselast
set cpoptions-=_

" UI/TUI/GUI
set guicursor+=t:ver25
set title
let &titlestring = (exists('$SSH_CONNECTION') ? 'SSH: ' : '') .. '%{fnamemodify(getcwd(),":t")}'

" Don't mess with 'tabstop', with 'expandtab' it isn't used.
" Set softtabstop=-1 to mirror 'shiftwidth'.
set expandtab shiftwidth=2 softtabstop=-1
set listchars+=trail:⣿
set list
let g:mapleader = "z,"
set undofile
set fileformats=unix,dos
" [i, [d
set path+=/usr/lib/gcc/**/include
" neovim
set path+=build/src/nvim/auto/**,.deps/build/src/**/,src,src/nvim
" DWIM 'includeexpr': make gf work on filenames like "a/…" (in diffs, etc.).
set includeexpr=substitute(v:fname,'^[^\/]*/','','')
let g:sh_noisk = 1
" set lazyredraw  " no redraws in macros. Disabled for: https://github.com/neovim/neovim/issues/22674
set ignorecase " case-insensitive searching
set smartcase  " but become case-sensitive if you type uppercase characters
set foldopen-=search
set timeoutlen=3000
set noshowmode " Hide the mode text (e.g. -- INSERT --)
set foldlevelstart=99 "open all folds by default
set shortmess+=cC
set nostartofline
set cursorline
set diffopt+=hiddenoff,linematch:60,foldcolumn:0
set formatoptions+=rno1l/
" don't syntax-highlight long lines
set synmaxcol=200
set linebreak
set nowrap

" autocomplete / omnicomplete / tags
set dictionary+=/usr/share/dict/words
set completeopt=menuone,noselect,noinsert,fuzzy,popup
set complete+=f,kspell
" Scanning unloaded buffers can be very slow.
set complete-=u
set wildignore+=tags,gwt-unitCache/*,*/__pycache__/*,build/*,build.?/*,*/node_modules/*
" Files with these suffixes get a lower priority when matching a wildcard
set suffixes+=.aux,.log,.dvi,.bbl,.blg,.brf,.cb,.ind,.idx,.ilg,.inx,.out,.toc
      \,.o,.obj,.dll,.class,.pyc,.ipynb,.so,.swp,.zip,.exe,.jar,.gz
" Better `gf`
set suffixesadd=.java,.cs

augroup my.config
  autocmd!

  autocmd FileType * autocmd CursorMoved * ++once if !&expandtab | setlocal listchars+=tab:\ \  | endif

  " Defaults for text-like buffers.
  autocmd InsertEnter * if &filetype ==# '' | exe 'runtime! after/ftplugin/text.vim' | endif
  autocmd FileType markdown,gitcommit runtime! after/ftplugin/text.vim

  autocmd BufReadCmd *.vsix call zip#Browse(expand("<amatch>"))
  autocmd BufReadPost *.i setlocal filetype=c
  " Custom autowrite/autosave:
  autocmd BufHidden,FocusLost,WinLeave,CursorHold * if &buftype=='' && !&readonly && filereadable(expand('%:p')) | silent lockmarks update ++p | endif

  " :help restore-cursor
  autocmd BufReadPre * autocmd FileType <buffer> ++once
    \ if !&diff && &ft !~# 'commit\|rebase' && line("'\"") > 1 && line("'\"") <= line("$") | exe 'normal! g`"' | endif

  autocmd BufNewFile,BufRead *.txt,README,INSTALL,NEWS,TODO if expand('<afile>:t') !=# 'CMakeLists.txt' | setf text | endif

  autocmd TextPutPost,TextYankPost * silent! lua vim.hl.hl_op {higroup='Visual', timeout=300}

  " autocmd VimEnter * if !empty($NVIM)
  "       \ |let g:r=jobstart(['nc', '-U', $NVIM],{'rpc':v:true})
  "       \ |let g:f=fnameescape(expand('%:p'))
  "       \ |noau bwipe
  "       \ |call rpcrequest(g:r, "nvim_command", "tabedit ".g:f)|qa|endif

  " if exists('##TextYankPost')
  "   autocmd TextYankPost * let g:yankring=get(g:,'yankring',[])
  "     \|call add(g:yankring, join(v:event.regcontents[:999], "\n"))|if len(g:yankring)>10|call remove(g:yankring, 0, 1)|endif
  " endif
augroup END

set wildcharm=<C-Z>
set wildoptions+=fuzzy

" scriptease
" TODO:
"   - g={motion} / g!{motion}
"   - :PP (pretty print expression)
nnoremap <leader>vs   :caddexpr join(map(split(execute('scriptnames'), '\n'), {k,v->matchstr(v,':\s*\zs.*')..':1: '}),"\n")<bar>copen<cr>
command! -addr=other -range=-1 -nargs=? -complete=command Time exe TimeCommand(<q-args>, <count>)
function! TimeCommand(cmd, count) abort
  let time = reltime()
  try
    if a:count > 1
      let i = 0
      while i < a:count
        execute a:cmd
        let i += 1
      endwhile
    else
      execute a:cmd
    endif
  finally
    let elapsed = reltime(time)
    redraw
    echomsg matchstr(reltimestr(elapsed), '.*\..\{,3\}') . ' seconds to run :'.a:cmd
  endtry
  return ''
endfunction

" Neovim/Vim development
autocmd BufEnter */.vim-src/* setlocal nolist
command! CdVim          exe 'e '.finddir(".vim-src", expand("~")."/neovim/**,".expand("~")."/dev/neovim/**")<bar>lcd %
command! NvimTestScreenshot put =\"local Screen = require('test.functional.ui.screen')\nlocal screen = Screen.new()\nscreen:attach()\nscreen:snapshot_util({},true)\"
func! GetVimref(...) abort
  let tagpat = '\v(\d+\.){2}(\d)+'
  let ref = (a:0 is 0 || empty(a:1)) ? matchstr(expand('<cWORD>'), tagpat) : matchstr(a:1, tagpat)
  if empty(ref) && (a:0 is 0 || empty(a:1))
    return expand('<cword>')
  endif
  return empty(ref) ? a:1 : 'v'..ref
endfunc
func! EditVimref(...) abort
  let ref = GetVimref(a:0 ? a:1 : '')
  let vimdir = luaeval('vim.fs.normalize(vim.fn.expand("~/dev/neovim/.vim-src/"))')
  if winnr('#') != 0
    wincmd p
    let cwd = luaeval('vim.fs.normalize(vim.fn.expand(vim.fn.getcwd()))')
    if cwd !=# vimdir
      " Switch back
      wincmd p
      split ~/dev/neovim/.vim-src/
      lcd %:h
    endif
  else
    split ~/dev/neovim/.vim-src/
    lcd %:h
  endif
  exe 'Gedit '..ref
endfunc
command! -nargs=? Vimref call EditVimref('<args>')
function! Cxn_py() abort
  vsplit
  terminal
  let py = isdirectory('venv') ? './venv/bin/python3' : 'python3'
  call chansend(&channel, py .. "\nimport pynvim\n")
  call chansend(&channel, "n = pynvim.attach('socket', path='".g:cxn."')\n")
endfunction
function! Cxn(addr) abort
  silent! unlet g:cxn
  tabnew
  if !empty(a:addr)  " Only start the client.
    let g:cxn = a:addr
    call Cxn_py()
    return
  endif
  terminal
  let nvim_path = v:progpath " executable('build/bin/nvim') ? 'build/bin/nvim' : 'nvim'
  call chansend(&channel, nvim_path." -u NORC\n")
  call chansend(&channel, ":let j=jobstart('nc -U ".v:servername."',{'rpc':v:true})\n")
  call chansend(&channel, ":call rpcrequest(j, 'nvim_set_var', 'cxn', v:servername)\n")
  call chansend(&channel, ":call rpcrequest(j, 'nvim_command', 'call Cxn_py()')\n")
endfunction
command! -nargs=* NvimCxn call Cxn(<q-args>)

command! Session if filereadable(stdpath('config').'/session.vim') | exe 'source '.stdpath('config').'/session.vim'
      \ | else | exe 'Obsession '.stdpath('config').'/session.vim' | endif

command! Tags !ctags -R -I EXTERN -I INIT --exclude='build*/**' --exclude='**/build*/**' --exclude='cdk.out/**' --exclude='**/cdk.out/**' --exclude='.vim-src/**' --exclude='**/dist/**' --exclude='node_modules/**' --exclude='**/node_modules/**' --exclude='venv/**' --exclude='**/site-packages/**' --exclude='data/**' --exclude='dist/**' --exclude='notebooks/**' --exclude='Notebooks/**' --exclude='*graphhopper_data/*.json' --exclude='*graphhopper/*.json' --exclude='*.json' --exclude='qgis/**'
  \ --exclude=.git --exclude=.svn --exclude=.hg --exclude="*.cache.html" --exclude="*.nocache.js" --exclude="*.min.*" --exclude="*.map" --exclude="*.swp" --exclude="*.bak" --exclude="*.pyc" --exclude="*.class" --exclude="*.sln" --exclude="*.Master" --exclude="*.csproj" --exclude="*.csproj.user" --exclude="*.cache" --exclude="*.dll" --exclude="*.pdb" --exclude=tags --exclude="cscope.*" --exclude="*.tar.*"
  \ *

]]

--- @param evnames string|string[]
--- @param group string|integer?
--- @param opts vim.api.keyset.create_autocmd?
--- @param fn fun(ev: vim.api.keyset.create_autocmd.callback_args)
local function nvim_on(evnames, group, opts, fn)
  opts = opts or {}
  opts.group = group
  opts.callback = fn
  vim.api.nvim_create_autocmd(evnames, opts or {})
end

vim.g['sneak#label'] = 1
vim.g['sneak#use_ic_scs'] = 1
vim.g['sneak#absolute_dir'] = 1
vim.cmd[[map <M-;> <Plug>Sneak_,]]

vim.g.surround_indent = 0
vim.g.surround_no_insert_mappings = 1

vim.g.obsession_no_bufenter = 1  -- https://github.com/tpope/vim-obsession/issues/40

vim.g.linediff_buffer_type = 'scratch'
vim.g.fugitive_legacy_commands = false
vim.g.diffs = {
  highlights = {
    treesitter = { max_lines = 1000 },
    vim = { max_lines = 1000 },
  },
  integrations = {
    fugitive = true,
    -- gitsigns = true,
  }
}

vim.g.clojure_fold = 1
vim.g.sexp_filetypes = ''
vim.g.salve_auto_start_repl = 1

if pcall(require, 'my.keymaps') then
  require('my.bufdelete')
  require('my.ctrl_s_shell')
  require('my.replace-op')
  require('my.winning')
end

-- TODO plugins:
--
-- lldb plugin
--    1. set breakpoints...
--        vim.diagnostic.set()({namespace}, {bufnr}, {diagnostics}, {opts})
--    2. write breakpoints to a lldbinit file
--    3. start nvim server in new tmux window:
--       :Start! lldb --source lldbinit --one-line run -- ~/dev/neovim/build/bin/nvim --headless --listen ~/.cache/nvim/debug-server.pipe
--    4. start nvim client in new tmux window
--       :Start ~/dev/neovim/build/bin/nvim --remote-ui --server ~/.cache/nvim/debug-server.pipe
vim.pack.add{

  -- Hint: to open files start with "+" or "-" from the terminal, prefix them with "./".
  --    nvim ./-foo
  --    nvim ./+foo
  'https://github.com/lewis6991/fileline.nvim',
  -- Open files from :term in the parent Nvim.
  -- 'https://github.com/brianhuster/unnest.nvim',

  'https://github.com/justinmk/vim-ipmotion.git',
  'https://github.com/justinmk/vim-gtfo.git',

  {
    src = 'https://github.com/glacambre/firenvim',
    -- build = function() vim.fn['firenvim#install'](0) end,
  },

  'https://github.com/justinmk/vim-sneak.git',

  'https://github.com/tpope/vim-characterize',
  'https://github.com/tpope/vim-apathy',
  'https://github.com/tpope/vim-dadbod',

  'https://github.com/barrettruth/diffs.nvim',
  'https://github.com/tpope/vim-fugitive',
  'https://github.com/tpope/vim-rhubarb',
  -- 'https://github.com/shumphrey/fugitive-gitlab.vim',
  { src = 'https://github.com/lewis6991/gitsigns.nvim' },
  'https://github.com/justinmk/guh.nvim',
  'https://github.com/justinmk/vim-ug',

  'https://github.com/tpope/vim-surround',

  'https://github.com/tpope/vim-eunuch',
  'https://github.com/tpope/vim-rsi',

  'https://github.com/tpope/vim-unimpaired',
  'https://github.com/tpope/vim-endwise',
  'https://github.com/tommcdo/vim-lion',
  'https://github.com/tommcdo/vim-exchange',

  'https://github.com/haya14busa/vim-edgemotion',

  'https://github.com/tpope/vim-obsession',

  'https://github.com/AndrewRadev/linediff.vim',
  'https://github.com/stevearc/quicker.nvim',
  'https://github.com/tpope/vim-dispatch',
  -- nmap yx       <Plug>(ReplSend)
  -- nmap yxx      <Plug>(ReplSendLine)
  -- xmap <Enter>  <Plug>(ReplSend)
  'https://github.com/justinmk/nvim-repl',

  'https://github.com/echasnovski/mini.completion',

  'https://github.com/mfussenegger/nvim-qwahl',
  -- Provides `require('tsht').nodes()`.
  'https://github.com/mfussenegger/nvim-treehopper',
  -- TODO:
  -- 'https://github.com/mfussenegger/nluarepl',
  -- 'https://github.com/mfussenegger/nvim-overfly',

  'https://github.com/inkarkat/vim-ingo-library',
  'https://github.com/inkarkat/vim-mark',

  'https://github.com/ibhagwan/fzf-lua',

  'https://github.com/tpope/vim-projectionist',

  'https://github.com/neovim/nvim-lspconfig',

  -- requires nvim-treesitter? :(
  -- 'https://github.com/yorickpeterse/nvim-tree-pairs',

  -- 'https://github.com/lewis6991/satellite.nvim',
  'https://github.com/folke/zen-mode.nvim',
}
-- On-demand plugins, not loaded until ":packadd …".
vim.pack.add({
  'https://github.com/NvChad/showkeys', -- Minimal, yet aesthetic, "screencast" tool.
  'https://github.com/mbbill/undotree',
  'https://github.com/guns/vim-sexp',
  'https://github.com/tpope/vim-salve',
  'https://github.com/tpope/vim-fireplace',
  'https://github.com/chrisbra/Colorizer',
  'https://codeberg.org/vi6jm/scry.nvim',
  'https://github.com/justinmk/vim-dirvish.git',
}, {
  load = function() end,
})

_G._myconfig = _G._myconfig or {}
local augroup = vim.api.nvim_create_augroup('my.config', {clear=false})

nvim_on({'SourcePost'}, augroup, nil, function(ev)
  -- local log = vim.log.new({ name = 'zzz', level=1 })
  -- log.info(vim.inspect(pluginname))
  local pluginname = vim.fs.basename(ev.file)
  if pluginname == 'scry.lua' and not package.loaded['scry'] then
    require('scry').setup{}
  end
end)

nvim_on({'UIEnter'}, augroup, nil, function()
  vim.cmd[[set guifont=Menlo:h20]]
  local client = vim.api.nvim_get_chan_info(vim.v.event.chan).client
  if client and client.name == "Firenvim" then
    vim.cmd[[
      set cmdheight=0 shortmess+=Wu scrolloff=0 laststatus=0 textwidth=9999
      nnoremap <expr> + '@_<cmd>set columns='..(v:count?v:count:'150')..' lines='..(v:count?v:count:'40')..'<cr>'
      nnoremap <D-v> "+p
      inoremap <D-v> <c-o>"+p
    ]]
  end
end)

vim.api.nvim_set_var('projectionist_heuristics', {
  ['package.json'] = {
    ['package.json'] = {['alternate'] = {'package-lock.json'}},
    ['package-lock.json'] = {['alternate'] = {'package.json'}},
  },
  ['*.sln'] = {
    ['*.cs'] = {['alternate'] = {'{}.designer.cs'}},
    ['*.designer.cs'] = {['alternate'] = {'{}.cs'}},
  },
  ['/*.c|src/*.c'] = {
    ['*.c'] = {['alternate'] = {'../include/{}.h', '{}.h'}},
    ['*.h'] = {['alternate'] = '{}.c'},
  },
  ['Makefile'] = {
    ['Makefile'] = {['alternate'] = 'CMakeLists.txt'},
    ['CMakeLists.txt'] = {['alternate'] = 'Makefile'},
  },
})

---@param ev {data: vim.event.lspattach.data}
nvim_on('LspAttach', augroup, nil, function(ev)
  vim.cmd([[
  nnoremap <buffer> K   <cmd>lua vim.lsp.buf.hover()<cr>
  " Get diagnostics only for current buffer (one client):
  " d = vim.diagnostic.get(0, {namespace=vim.lsp.diagnostic.get_namespace(vim.lsp.get_clients({buf=0})[1].id)})
  " vim.fn.setqflist(vim.diagnostic.toqflist(d))
  nnoremap <buffer> grq <cmd>lua vim.diagnostic.setqflist()<cr>
  nnoremap <buffer> gO  <cmd>FzfLua lsp_document_symbols<cr>
  nnoremap <buffer> gr/ <cmd>FzfLua lsp_workspace_symbols<cr>
  nnoremap <buffer> gd  <cmd>lua vim.lsp.buf.definition()<cr>
  nnoremap <buffer> gi  <cmd>lua vim.lsp.buf.implementation()<cr>
  ]])

  vim.keymap.set('n', '<bs>', function()
    vim.diagnostic.config({ virtual_lines = not vim.diagnostic.config().virtual_lines })
    vim.lsp.inlay_hint.enable(not vim.lsp.inlay_hint.is_enabled())
  end, { buffer = 0, desc = 'Toggle verbose diagnostics and inlay_hints.' })
  vim.keymap.set('n', 'gK', function() vim.diagnostic.open_float() end, { buffer = 0, desc = 'Toggle diagnostics window.' })

  -- CTRL-space (insert-mode) manually triggers LSP completion.
  vim.keymap.set('i', '<c-space>', function()
    vim.notify_once('activated lsp completion ...')
    vim.lsp.completion.enable(true, ev.data.client_id, ev.buf, {
      autotrigger = true,
    })
    vim.lsp.completion.get()
    -- vim.cmd[[redraw | echo '']]
  end, { buffer = 0 })

  -- nvim_on('LspProgress', augroup, nil, function(ev)
  --   local value = ev.data.params.value
  --   local clientId = ev.data.client_id
  --   local client = assert(vim.lsp.get_clients({id = clientId})[1])
  --   local msgId = ('progress-lsp-%s-%s'):format(clientId, value.title)
  --   local title = ('[%s] %s'):format(client.name or clientId, value.title)
  --
  --   vim.api.nvim_echo({ { value.message or 'done' } }, false, {
  --     id = msgId,
  --     kind = 'progress',
  --     title = title,
  --     status = value.kind ~= 'end' and 'running' or 'success',
  --     percent = value.percentage,
  --   })
  -- end)
end)

local function config_lsp()
  vim.lsp.enable('ts_ls')
  vim.lsp.enable('bashls')

  vim.lsp.config('emmylua_ls', {
    cmd = { 'emmylua_ls' },
    filetypes = { 'lua' },
    root_markers = { { '.emmyrc.json', '.luarc.json' }, '.git' },
    --- TODO: missing @type lspconfig.settings.emmylua_ls
    settings = {
      emmylua = {
        runtime = {
          version = 'LuaJIT',
        },
        workspace = {
          library = {
            vim.env.VIMRUNTIME,
            -- For LSP Settings Type Annotations: https://github.com/neovim/nvim-lspconfig#lsp-settings-type-annotations
            vim.api.nvim_get_runtime_file('lua/lspconfig', false)[1],
          },
        },
        diagnostics = {
          globals = { 'vim' },
        },
      },
    },
  })
  vim.lsp.enable('emmylua_ls')

  vim.lsp.config('clangd', {
    cmd = { [[/opt/homebrew/opt/llvm/bin/clangd]] },
    -- on_exit = function(...)
    --   require'vim.lsp.log'.error('xxx on_exit: '..vim.inspect((...)))
    -- end,
  })
  vim.lsp.enable('clangd')
end

local function config_term_esc()
  vim.keymap.set('t', '<C-[>', [[<C-\><C-N>]])
  -- Map ESC to ESC, so we have a way to send literal ESC.
  vim.keymap.set('t', '<Esc>', '<Esc>')

  -- :terminal-nested Nvim:
  if vim.env.NVIM then
    local function parent_chan()
      local ok, chan = pcall(vim.fn.sockconnect, 'pipe', vim.env.NVIM, {rpc=true})
      if not ok then
        vim.notify(('failed to create channel to $NVIM: %s'):format(chan))
      end
      return ok and chan or nil
    end

    local didset = false
    local chan = assert(parent_chan())
    local function map_parent(lhs)
      -- Map `lhs` in the parent so it gets sent to the child (this) Nvim.
      local map = vim.rpcrequest(chan, 'nvim_exec_lua', [[return vim.fn.maparg(..., 't', false, true)]], { lhs }) --[[@as table<string,any>]]
      if map.rhs == [[<C-\><C-N>]] then
        vim.rpcrequest(chan, 'nvim_exec_lua', [[vim.keymap.set('t', ..., '<Esc>', {buffer=0})]], { lhs })
        didset = true
      end
    end
    -- Don't map ESC. So we have a way to send literal ESC.
    -- map_parent('<Esc>')
    map_parent('<C-[>')
    vim.fn.chanclose(chan)

    -- Restore the mapping(s) on VimLeave.
    if didset then
      nvim_on({'VimLeave'}, augroup, nil, function()
        local chan2 = assert(parent_chan())
        vim.rpcrequest(chan2, 'nvim_exec2', [=[
          " tunmap <buffer> <Esc>
          tunmap <buffer> <C-[>
        ]=], {})
      end)
    end
  end
end

local function config_fzf()
  require('fzf-lua').setup({ fzf_colors = true })
  -- Search full-text or filenames.
  -- TODO: ignore dirs: build .git venv .vim-src .deps .vscode-test node_modules .coverage
  vim.keymap.set('n', '<M-/>', function()
    if vim.v.count == 0 then
      vim.cmd 'FzfLua files'
      return
    end
    require'fzf-lua'.live_grep({
      cmd = 'git grep --line-number --column --color=always -v "^[[:space:]]*$"'
    })
  end)

  vim.cmd[=[
    " Search MRU files
    nnoremap <silent>       <M-\> :FzfLua oldfiles<cr>
    nnoremap <silent><expr> <C-\> v:count ? 'mS:<C-U>FzfLua lines<CR>' : ':<C-U>FzfLua buffers<CR>'
    " Search buffer contents.
    nnoremap <silent> g/    :FzfLua lines<cr>
    nnoremap <silent> gO    :FzfLua btags<cr>
    nnoremap <silent> gr/   :FzfLua tags<cr>
  ]=]
end

--- Map ":'<,'>s/" to ":'<,'>s/\%V".
--- @diagnostic disable-next-line: unused-function, unused-local
local function cmdline_sub()
  local skip = false

  local function map_cmdline_sub()
    local cmd = vim.fn.getcmdline()
    -- TODO: Nvim bug: this shows an error in some cases, despite pcall():
    -- Possibly related to: https://github.com/neovim/neovim/commit/72b0bfa1fb7e897e5126aabae718a5480f466b9e
    --    CmdlineChanged Autocommands for "*": Vim(append):E115: Missing quote: '
    --    CmdlineChanged Autocommands for "*": Vim(append):E115: Missing quote: 'e
    --    CmdlineChanged Autocommands for "*": Vim(append):E115: Missing quote: 'ed
    --    CmdlineChanged Autocommands for "*": Vim(append):E115: Missing quote: 'edi
    --    ...
    local ok, rv = pcall(vim.api.nvim_parse_cmd, cmd, {})

    if ok and rv.cmd == 'substitute' and cmd:match("'<,'>s[^u ]") then
      skip = true
      vim.fn.setcmdline(cmd..[[\%V]])
    end
  end
  vim.api.nvim_create_autocmd('CmdlineEnter', {
    group = augroup,
    callback = function()
      skip = false
    end
  })
  vim.api.nvim_create_autocmd('CmdlineChanged', {
    group = augroup,
    desc = 'my.config:cmdline_sub()',
    callback = function()
      if not skip then
        map_cmdline_sub()
      end
    end
  })
end

local function config_theme()
  -- theme/colorscheme
  local function fix_colorscheme()
    vim.cmd[[
      if !&termguicolors
        highlight SpellBad guibg=Red guifg=White
        highlight CursorLine ctermbg=235
        highlight Comment ctermfg=gray
      endif
      highlight Visual guibg=fg guifg=bg
      highlight MsgSeparator guibg=bg guifg=fg
      highlight Pmenu guibg=bg
      highlight PmenuThumb guibg=NvimLightGrey1
      highlight QuickFixLine guifg=None guibg=NvimDarkCyan
    ]]
  end
  nvim_on({'ColorScheme'}, augroup, nil, fix_colorscheme)
  fix_colorscheme()
end

local function config_tabline()
  -- 'tabline'
  vim.cmd[[highlight TabLineSel guibg=bg guifg=fg ctermbg=white ctermfg=black]]
  _G._myconfig.tablabel = function(n)
    local buflist = vim.fn.tabpagebuflist(n)
    local winnr = vim.fn.tabpagewinnr(n)
    local tabdir = vim.fn.getcwd(-1, n)
    local has_tabdir = vim.fn.getcwd(-1, -1) ~= tabdir
    if has_tabdir then
      return ('CWD: %s/'):format(vim.fn.fnamemodify(tabdir, ':t'))
    end
    local bufname = vim.fn.bufname(buflist[winnr])
    local isdir = bufname:sub(#bufname) == '/'
    local name = vim.fn.fnamemodify(bufname, isdir and ':h:t' or ':t') .. (isdir and '/' or '')
    name = name:len() > 20 and name:sub(1, 20) .. '…' or name
    return name == '' and 'No Name' or ' ' .. name
  end
  _G._myconfig.tabline = function()
    local s = ''
    for i = 1, vim.fn.tabpagenr('$') do
      -- Highlight group.
      local hlgroup = (i == vim.fn.tabpagenr() and '%#TabLineSel#' or '%#TabLine#')
      -- %T: set the tabpage number (for mouse clicks).
      s = s .. ('%s%%%dT %%{v:lua._myconfig.tablabel(%d)} '):format(hlgroup, i, i)
    end
    -- After last tab: Fill with TabLineFill. Reset tabpage nr. Right-align the "close" (X) button.
    return s .. '%#TabLineFill#%T%=%#TabLine#%999XX'
  end

  vim.go.tabline='%!v:lua._myconfig.tabline()'
end

local function config_term()
  nvim_on('TermOpen', nil, { pattern = { '{term,shell}://*', ':shell*' } },function()
    vim.cmd[=[
      " Enable prompt sign in :terminal buffers.
      setlocal signcolumn=auto

      nnoremap <silent><buffer> <cr> i<cr><c-\><c-n>
      nnoremap <silent><buffer> <c-c> i<c-c><c-\><c-n>
    ]=]
  end)
  nvim_on('TermRequest', augroup, nil,  function(ev)
    if string.match(ev.data.sequence, '^\027]133;A') then
      -- OSC 133: shell-prompt
      local lnum = ev.data.cursor[1]
      vim.api.nvim_buf_set_extmark(ev.buf, vim.api.nvim_create_namespace('my.terminal.prompt'), lnum - 1, 0, {
        -- Replace with sign text and highlight group of choice
        sign_text = '∙',
        -- sign_hl_group = 'SpecialChar',
      })
    end

    local val, n = string.gsub(ev.data.sequence, '^\027]7;file://[^/]*', '')
    if n > 0 then
      -- OSC 7: dir-change
      local dir = val
      assert(vim.fn.isdirectory(dir) ~= 0, 'invalid dir: '..dir)
      if vim.api.nvim_get_current_buf() == ev.buf then
        vim.cmd.bcd(dir)
      end
    end
  end)
end

nvim_on('TextYankPost', augroup, nil, function(ev)
  -- Remove cruft from text copied from :terminal output.
  if vim.bo[ev.buf].buftype == 'terminal' then
    local vev = vim.v.event
    local reg, regtype = vev.regname == '' and '"' or (vev.regname), vev.regtype

    local text = table.concat(vev.regcontents, '\n')
      :gsub('^(%s*)⏺', '%1 ') -- AI chat cruft.
      :gsub('^(%s*)❯', '%1 ') -- AI chat cruft.
      :gsub('[ \t]+\n', '\n') -- Trim trailing whitespace.
      :gsub('[ \t]+$', '')
    local lines = vim.split(vim.text.indent(0, text), '\n')
    -- Deferred: writing a register (and the clipboard provider) from inside the yank is unsafe.
    vim.schedule(function()
      vim.fn.setreg(reg, lines, regtype)
    end)
  end

  -- yankring
  if vim.v.event.operator == 'y' then
    for i = 9, 1, -1 do -- Shift all numbered registers.
      vim.fn.setreg(tostring(i), vim.fn.getreg(tostring(i - 1)))
    end
  end
end)

-- Never scroll past end-of-buffer. (Never show "filler lines".)
nvim_on('WinScrolled', augroup, nil,  function(ev)
  local win = assert(tonumber(ev.match))
  if vim.wo[win].scrollbind or vim.wo[win].wrap then
    -- XXX: May un-sync 'scrollbind' windows. May cause infinite loop with 'wrap'.
    return
  end
  local buf = vim.api.nvim_win_get_buf(win)
  local line_count = vim.api.nvim_buf_line_count(buf)
  local win_height = math.min(vim.api.nvim_win_get_height(win), line_count)

  -- top line number + window height should be <= line_count
  local last_visible_line = vim.fn.line('w0', win) + win_height - 1
  local out_of_buf_lines = last_visible_line - line_count

  if out_of_buf_lines > 0 then
    vim._with({ win=win }, function()
      vim.fn.winrestview({
        topline = math.max(1, line_count - win_height + 1),
      })
      -- https://github.com/neovim/neovim/issues/35633#issuecomment-3256274806
      vim.api.nvim_feedkeys(vim.keycode('<Ignore>'), 'ni', false)
    end)
  end
end)

-- dir.lua
nvim_on({'FileType'}, augroup, { pattern = 'directory' }, function()
  local ns = vim.api.nvim_create_namespace('my.dir.classify')
  local glyph = {
    fifo = '|', socket = '=', char = '%', block = '#',
  }
  vim.api.nvim_set_decoration_provider(ns, {
    on_win = function(_, _, buf)
      return vim.bo[buf].filetype == 'directory'
    end,
    on_range = function(_, _, buf, row)
      local dir = vim.api.nvim_buf_get_name(buf)
      local name = vim.api.nvim_buf_get_lines(buf, row, row + 1, true)[1]
      local path = vim.fs.joinpath(dir, (name:gsub('/$', '')))
      local stat = vim.uv.fs_lstat(path) or {}
      local exe = stat.type == 'file' and bit.band(stat.mode, tonumber('111', 8)) ~= 0
      local char = glyph[stat.type] or (exe and '*')
      if char then
        vim.api.nvim_buf_set_extmark(buf, ns, row, #name, {
          virt_text = { { char, 'Dimmed' } },
          virt_text_pos = 'overlay',
          ephemeral = true,
        })
      end
      if stat.type == 'link' then
        local target = vim.uv.fs_readlink(path) or '?'
        vim.api.nvim_buf_set_extmark(buf, ns, row, 0, {
          virt_text = { { '-> ' .. target, 'Dimmed' } },
          virt_text_pos = 'eol',
          ephemeral = true,
        })
      end
      return row + 1
    end,
  })
end)

if vim.g.vscode then
  require('my.vscode-neovim')
else
  require('vim._core.ui2').enable({msg={target='cmd'}})

  vim.keymap.set('i', '<c-s-space>', function()
    if vim.g.minicompletion_disable == nil then
      require('mini.completion').setup{}
      vim.g.minicompletion_disable = false
      vim.notify('mini.completion ON')
      return
    end
    vim.g.minicompletion_disable = not vim.g.minicompletion_disable
    vim.notify('mini.completion ' .. (vim.g.minicompletion_disable and 'OFF' or 'ON'))
  end)

  require('quicker').setup{}
  require('gitsigns').setup{
    signs_staged_enable = false,
    current_line_blame = true,
    current_line_blame_opts = {
      virt_text_pos = 'eol_right_align', -- 'eol' | 'overlay' | 'right_align'
    },
  }
  vim.cmd([[
    hi! link GitSignsChange Normal
    nnoremap Up <cmd>lua require('gitsigns').preview_hunk_inline()<cr>
    nmap UP Up
  ]])

  config_term_esc()
  config_term()
  config_tabline()
  config_lsp()
  config_fzf()
  -- cmdline_sub()
  config_theme()
end

if vim.fn.exists('##CmdAtom') == 1 then
  -- local last_atom ---@type vim.event.cmdatom.data?
  -- local last_edit ---@type vim.event.cmdatom.data?

  vim.api.nvim_create_autocmd('CmdAtom', {
    -- pattern = { 'motion', 'mapping' },
    desc = 'Remembers the most-recent user action',
    group = augroup,
    ---@param ev {data: vim.event.cmdatom.data}
    callback = function(ev)
      local atom = ev.data
      if not vim.api.nvim_buf_is_valid(ev.buf) then
        return -- Buffer was wiped before this (deferred) event.
      end
      local lhs = atom.lhs or ''
      local keys = atom.keys or ''
      local is_redo_or_undo = atom.changed and (atom.undoseq or 0) <= (vim.b[ev.buf].maxseq or 0)
      vim.b[ev.buf].maxseq = vim.fn.undotree(ev.buf).seq_last
      if atom.keys == '' then
        -- Unreplayable Visual op.
      elseif atom.changed and not is_redo_or_undo and lhs ~= '.' then
        vim.g.last_edit = atom
      elseif not atom.changed
        and not is_redo_or_undo
        and not lhs:match('^[,hjkl]$')
        and not keys:match('^[,hjkl]$')
        and vim.trim(keys) ~= ':'
        and (atom.type ~= 'excmd' or vim.trim(keys) ~= ':' .. vim.trim(vim.fn.histget(':', -1))) -- Use @: instead.
        and atom.type ~= 'insert'
      then
        vim.g.last_atom = atom
      elseif vim.g.debug then
        local oneline = table.concat(vim.split(vim.inspect(atom), '%s+'), ' ')
        vim.print(('skipped: %s'):format(oneline))
      end
    end,
  })

  ---@param atom? vim.event.cmdatom.data
  local function replay(atom)
    if not atom then
      vim.print('no `atom`')
      return
    end
    local keys = (atom.keys or atom.lhs):rep(vim.v.count1) -- "3." repeats 3 times.
    vim.api.nvim_feedkeys(keys, atom.keys and 'ni' or 'mi', false)
    if vim.g.debug then
      local oneline = table.concat(vim.split(vim.inspect(atom), '%s+'), ' ')
      vim.print(('atom: sent "%s", %s'):format(keys, oneline))
    end
  end

  vim.keymap.set('n', ',', function()
    replay(vim.g.last_atom)
  end)

  vim.keymap.set('n', '.', function()
    -- Multicursors: degrade to builtin "." (cascades).
    local mc = vim.api.nvim_create_namespace('nvim.multicursor')
    if #vim.api.nvim_buf_get_extmarks(0, mc, 0, -1, { limit = 1 }) > 0 then
      vim.api.nvim_feedkeys(('%s.'):format(vim.v.count > 0 and vim.v.count or ''), 'ni', false)
      return
    end
    replay(vim.g.last_edit)
  end)

  -- Track the last 20 atoms.
  local atom_ring = {} ---@type vim.event.cmdatom.data[]
  vim.api.nvim_create_autocmd('CmdAtom', {
    desc = 'Remembers the 20 most-recent user actions',
    group = augroup,
    callback = function(ev)
      if not (ev.data.lhs or ''):match('^[ ,.u]$') and vim.fn.getcmdwintype() == '' then
        atom_ring[#atom_ring + 1] = ev.data
        if #atom_ring > 20 then
          table.remove(atom_ring, 1)
        end
      end
    end,
  })
  -- [count]<space> shows a cmdwin where the user can edit/save the last [count] atoms as a "macro".
  -- <space> (no count) replays it.
  vim.keymap.set('n', '<Space>', function()
    local count = vim.v.count
    count = math.min(count, #atom_ring)
    if count == 0 then -- Replay the saved macro.
      local macro = vim.g.atom_macro or {}
      for i = #macro, 1, -1 do -- Feed in reverse ("i" inserts before typeahead).
        local step = macro[i]
        vim.api.nvim_feedkeys(vim.keycode(step.keys or step.lhs), step.keys and 'ni' or 'mi', false)
      end
      return
    end
    local parts = {}
    for i = #atom_ring - count + 1, #atom_ring do
      local a = atom_ring[i]
      local keys = a.keys or ('%s%s'):format(a.count or '', a.lhs)
      local field = a.keys and 'keys' or 'lhs'
      parts[#parts + 1] = ('{%s=%q},'):format(field, vim.fn.keytrans(keys))
    end
    local cmd = ('lua vim.g.atom_macro = { %s }'):format(table.concat(parts, ' '))
    -- Draft it on the cmdline; CTRL-F opens the cmdwin to edit it.
    vim.api.nvim_feedkeys((':%s%s'):format(cmd, vim.keycode('<C-f>')), 'ni', false)
  end)

end

vim.g.guh_debug = 'debug'
vim.keymap.set('n', 'gb', function()
  require('guh.util_gb_tmp').goto_file_at_cursor()
end)

vim.cmd[[silent! source ~/.vimrc.local]]
