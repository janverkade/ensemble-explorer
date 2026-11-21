# load_all.R -- source all modules in order. Run from the project root.
# Usage: source("load_all.R")

for (f in sort(list.files("R", pattern = "^[0-9]{2}_.*\\.R$", full.names = TRUE))) {
  source(f)
}
