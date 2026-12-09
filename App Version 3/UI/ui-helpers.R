card_box <- function(...) {
  div(style = "background: white;
      border-top: 4px solid #1F5A7A;
      border-left: 1px solid #dee2e6;
      border-right: 1px solid #dee2e6;
      border-bottom: 1px solid #dee2e6;
      border-radius: 8px;
      padding: 12px;
      margin-bottom: 10px;
      box-shadow: 0 2px 6px rgba(0,0,0,0.15);",...)
}

title_card <- function(title, subtitle) {
  div(style = "background:#f8f9fa;
      border:1px solid #dee2e6;
      border-left:4px solid #1F5A7A;
      border-radius:8px;
      padding:12px;
      margin-top:10px;
      margin-bottom:15px;",
      h3(title, style = "margin-top:0; margin-bottom:5px;"),
      p(subtitle, style = "margin-bottom:0;"))}

sidebar_section <- function(title, icon_name, ..., open = FALSE) {
  card_box(tags$details(
    open = if (open) TRUE else NULL,
    tags$summary(
      style = "cursor:pointer; font-weight:600; font-size:18px; user-select:none; margin-bottom:8px;",
      icon(icon_name), paste0(" ", title)),
    ...))
}

info_tip <- function(text) {
  bslib::tooltip(
    tags$span(icon("circle-info"), tabindex = "0",
              `aria-label` = "More information"),
    text)
}