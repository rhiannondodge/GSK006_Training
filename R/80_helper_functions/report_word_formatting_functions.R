heading1_text <- function(text_to_print) {
  paste0('::: {custom-style="*Head01"}\n', text_to_print, '\n:::')
}

heading2_text <- function(text_to_print) {
  paste0('::: {custom-style="*Head02"}\n', text_to_print, '\n:::')
}

heading3_text <- function(text_to_print) {
  paste0('::: {custom-style="*Head03"}\n', text_to_print, '\n:::')
}

heading4_text <- function(text_to_print) {
  paste0('::: {custom-style="*Head04"}\n', text_to_print, '\n:::')
}

body_text <- function(text_to_print) {
  paste0('::: {custom-style="*Body"}\n', text_to_print, '\n:::')
}