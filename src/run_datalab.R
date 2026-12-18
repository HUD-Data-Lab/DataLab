# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU Affero General Public License as published
# by the Free Software Foundation, either version 3 of the License, or
# any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
# GNU Affero General Public License for more details at
# <https://www.gnu.org/licenses/>.


# This script is meant to orchestrate the initialization of the Test Kit repo.
# Will later determine whether should orchestrate all parts of pipeline not organized as a self-contained ShinyApp.

# ====================
# Setup Environment
# ====================

# 1. Initialize package dependencies
source(
    "https://raw.githubusercontent.com/HUD-Data-Lab/DataLab/dev/src/datalab_packages.R"
)

# 2. Initialize configuration
source(
    "https://raw.githubusercontent.com/HUD-Data-Lab/DataLab/dev/src/datalab_config.R"
)

## Note: datalab_config creates helper function `repo_url` for future source() calls

# 3. Load reference definitions
source(
    repo_url("src/datalab_reference.R")
)

# 4. Load reuseable functions
source(
    repo_url("src/datalab_functions")
)

## Add status message

# 5. Extract HMIS data
source(
    repo_url("src/00_read_hmis_csv.R")
)

# 6. Transform HMIS data
source(
    repo_url("src/DataLab.R")
)
