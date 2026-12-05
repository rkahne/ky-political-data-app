# Launch the ShinyApp (Do not remove this comment)
# To deploy, run: rsconnect::deployApp()
# Or use the blue button on top of this file
# Tunnel (live PG17 primary, kypol-pg17 since 2026-07-13; NOT the retired 157.245.254.28):
# ssh -L 127.0.0.1:5433:127.0.0.1:5432 -i ~/.ssh/home_desktop_25 root@68.183.30.165 -N
pkgload::load_all(export_all = FALSE,helpers = FALSE,attach_testthat = FALSE)
options( "golem.app.prod" = TRUE)
kypoliticaldata::run_app() # add parameters here (if any)
