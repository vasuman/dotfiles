" Vim skips its own defaults once a vimrc exists, so load them explicitly
source $VIMRUNTIME/defaults.vim

" Display
set number relativenumber
set laststatus=2
silent! colorscheme retrobox

" Search: case-insensitive unless you type a capital
set ignorecase smartcase hlsearch

" Indentation (filetype plugins can override this)
set expandtab shiftwidth=4 softtabstop=-1 autoindent

" Files: undo survives restarts, no swap files
set hidden autoread noswapfile
set undofile undodir=~/.vim/undo
call mkdir(expand('~/.vim/undo'), 'p', 0o700)

" Behaviour
set clipboard=unnamed
set splitright splitbelow
set wildmode=longest:full,full wildoptions=pum

" Cursor: bar in insert, underline in replace, block in normal
let &t_SI = "\e[6 q"
let &t_SR = "\e[4 q"
let &t_EI = "\e[2 q"

" Mappings
let mapleader = ' '
nnoremap <silent> <Esc><Esc> :nohlsearch<CR>
nnoremap <leader>w :write<CR>
nnoremap <leader>b :ls<CR>:buffer<Space>
nnoremap <leader>f :find<Space>
set path+=**
