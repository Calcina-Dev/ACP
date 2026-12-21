library(shiny)

ui_test <- tags$button(
  id = "btn_abrir_modal_consolidar",
  class = "ek-floating-consolidar-btn action-button",
  type = "button",
  title = "Consolidar datos en BD Test para proceder a la auditoría",
  tags$span(class = "floating-btn-text", "Consolidar"),
  tags$span(class = "floating-btn-arrow", icon("arrow-right"))
)

cat(as.character(ui_test), "\n")
