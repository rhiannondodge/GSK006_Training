if(debug_print) print(glue::glue("Enter: /R/70_output_report.R"))

rmarkdown::render(glue::glue("./Rmarkdown/{registry_abbreviation}_report.Rmd")
                  ,output_format = "word_document"
                  ,output_file = glue::glue("{project_reports_folder}{registry_abbreviation}_report.docx")
                  ,output_options = list(reference_docx = "../supporting_files/thermo_template.docx"))


title_page_path <- "./supporting_files/title_page.docx"
main_content_path <- glue::glue("{project_reports_folder}{registry_abbreviation}_report.docx")
final_output_path <- glue::glue("{project_reports_folder}{registry_abbreviation}_report_final.docx")

# Read the title page document
title_page_doc <- officer::read_docx(title_page_path)

# Read the main content document
main_content_doc <- officer::read_docx(main_content_path)

# Combine the documents
combined_doc <- officer::body_add_docx(title_page_doc, src = main_content_path, pos = "after")

# Save the final document
print(combined_doc, target = final_output_path)
