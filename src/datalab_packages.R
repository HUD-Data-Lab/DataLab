# Required packages
required_packages <- c(
    "readxl",
    "janitor",
    "data.table",
    "lubridate",
    "tidyverse",
    "archive"
)

# Identify missing packages
missing_packages <- required_packages[
    !vapply(
        required_packages,
        requireNamespace,
        logical(1),
        quietly = TRUE
    )
]

# Install missing packages
if (length(missing_packages) > 0) {
    install.packages(missing_packages)
}

# Load packages
invisible(
    lapply(
        required_packages,
        library,
        character.only = TRUE
    )
)
