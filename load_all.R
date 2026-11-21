# load_all.R -- source all modules in order.
# Usage (from the project root): source("load_all.R")
# The app sets options(ensemble.root = <project root>) first, so that paths do
# not depend on the working directory.

root <- getOption("ensemble.root", default = normalizePath(getwd()))
for (f in sort(list.files(file.path(root, "R"), pattern = "^[0-9]{2}_.*\\.R$",
                          full.names = TRUE))) {
  source(f)
}
