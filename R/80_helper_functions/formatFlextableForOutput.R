if(debug_print) print(glue::glue("Enter: /R/80_helper_functions/formatFlextableForOutput.R"))
# Add common formatting to flextable output
#   FUNCTION: formatFlextableForOutput()
#           Apply predefined formatting for flextable output before outputting to Word
#
#   Input: flextableObject The flextable object to be formatted
#
#   Returns: formattedFlextableObject The formatted flextable object
formatFlextableForOutput <- function(flextableObject){
  
  
  
  formattedFlextableObject <- flextableObject |>
    flextable::set_table_properties(layout = "autofit") |>
    flextable::fontsize(part = "header", size = 8) |>
    flextable::fontsize(part = "body", size = 8) |>
    flextable::fontsize(part = "footer", size = 8) |>
    flextable::padding(padding.bottom = 0.1, part = "all") |>
    flextable::padding(padding.top = 0.1, part = "all") |>
    flextable::hline_top(part = "footer") |>
    flextable::hline_bottom(part = "header") |>
    flextable::align(align = "center", part = "header") |>
    flextable::align(i = 1, j = 1, align = "left", part = "header") |>
    flextable::bold(i = grep("^\\.",rownames(flextableObject$body$dataset))) |>
    flextable::bold(i = 1, part = "header") |>
    flextable::bg(i = 1, part = "header", bg = "#54585A") |>
    flextable::color(i = 1, part = "header", color = "white") |>
    flextable::border_inner(part = "body", border = fp_border(color = "gray", width = 0.5)) |>
    flextable::border_outer(part = "body", border = fp_border(color = "gray", width = 0.5))
  
  return(formattedFlextableObject)
}