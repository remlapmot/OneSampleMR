docs:
    Rscript -e "devtools::document()"
check: docs
    Rscript -e "devtools::check()"
install: docs
    Rscript -e "devtools::install(build_vignettes = FALSE)"
dev:
    Rscript -e "pak::local_install_dev_deps()"
build: docs
    Rscript -e "devtools::build()"
test:
    Rscript -e "devtools::test()"
