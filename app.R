# app.R
# Rhino Application Entry Point

# Every local static link in the served page carries a version made from the
# file's contents, so a deploy reaches returning visitors whose browser or the
# proxy still holds the old file (app/logic/static_versions.R).
shiny_app <- rhino::app()
box::use(app/logic/static_versions[with_static_versions])
with_static_versions(shiny_app)

# For development without rhino package:
# box::use(app/main)
# shiny::shinyApp(main$ui, main$server)
