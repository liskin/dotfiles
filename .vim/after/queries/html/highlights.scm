; extends

((comment) @_conceal
  (#lua-match? @_conceal "^<!%-%- +presenting:")
  (#set! conceal "")
  (#set! conceal_lines ""))

((comment) @_conceal
  (#lua-match? @_conceal "^<!%-%- +vim:")
  (#set! conceal "")
  (#set! conceal_lines ""))

((comment) @_conceal
  (#lua-match? @_conceal "^<!%-%- +conceal:")
  (#set! conceal "")
  (#set! conceal_lines ""))

; TODO: only load this for presenting.nvim
