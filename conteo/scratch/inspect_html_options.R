lines <- readLines('http://127.0.0.1:7868')
sel_lines <- grep('filtro_master_semana', lines)
if (length(sel_lines) > 0) {
  start <- sel_lines[1]
  cat(paste(lines[start:min(length(lines), start+50)], collapse = '\n'))
}
