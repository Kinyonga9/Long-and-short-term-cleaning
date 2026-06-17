# Github setup
# account already created

library(usethis)
library(gitcreds)

# Connect R to github
create_github_token()
gitcreds::gitcreds_set()

# configuration
use_git_config(user.name = "Kinyonga9", user.email = "leelachanner@yahoo.co.uk")

# Put project up onto github
use_github()

usethis::use_git

# Create a readme directly in R
use_readme_md()


