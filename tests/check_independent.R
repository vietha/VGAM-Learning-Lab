# Verify the deployable app in isolation; leave all local reference files untouched.
project <- normalizePath('.')
stage <- tempfile('vgam-independent-')
dir.create(stage)
stopifnot(all(file.copy(file.path(project,c('app.R','R','www','tests')),stage,recursive=TRUE)))
stopifnot(!dir.exists(file.path(stage,'VGAM-Workshop-DEC2026')))
if(requireNamespace('rsconnect',quietly=TRUE)) {
  deployment <- rsconnect::listDeploymentFiles(project)
  stopifnot(!any(grepl('^VGAM-Workshop-DEC2026(/|$)',deployment)),
    all(c('app.R','www/workshop-figures/psi-11.png','www/examples/parameter-space-inference.R') %in% deployment))
  cat('Deployment excludes local workshop materials and retains bundled assets.\n')
}
setwd(stage)
source('tests/check.R',chdir=FALSE)
cat('All checks passed without the source workshop directory.\n')
