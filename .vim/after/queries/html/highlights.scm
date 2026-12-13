; extends

((comment) @_conceal
  (#lua-match? @_conceal "^<!%-%- +presenting: ")
  (#set! conceal "")
  (#set! conceal_lines ""))
