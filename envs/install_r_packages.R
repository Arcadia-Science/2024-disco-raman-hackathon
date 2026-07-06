library(devtools)

# Pinned to a specific commit so the environment is reproducible even if the
# upstream default branch changes.
devtools::install_github("Arcadia-Science/arcadia-color-brewer",
                         ref = "a51ce4c1f06707a84686db7a7d182a81e24c83e3")
