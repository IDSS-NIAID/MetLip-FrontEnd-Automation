pkgname <- "MetLipAutomation"
source(file.path(R.home("share"), "R", "examples-header.R"))
options(warn = 1)
options(pager = "console")
library('MetLipAutomation')

base::assign(".oldSearch", base::search(), pos = 'CheckExEnv')
base::assign(".old_wd", base::getwd(), pos = 'CheckExEnv')
cleanEx()
nameEx("append_project_name")
### * append_project_name

flush(stderr()); flush(stdout())

### Name: append_project_name
### Title: Append a user-entered project name as a new column
### Aliases: append_project_name

### ** Examples

df <- data.frame(id = 1:3)
append_project_name(df, "ABC123")




cleanEx()
nameEx("generate_sample_meta_data")
### * generate_sample_meta_data

flush(stderr()); flush(stdout())

### Name: generate_sample_meta_data
### Title: generate_sample_meta_data Function to create the sample meta
###   data using input from the collaborator
### Aliases: generate_sample_meta_data

### ** Examples

generate_sample_meta_data(project_id = 'abc123',
                          conditions = c('stim', 'control'),
                          matrices = c('plasma', 'kidney', 'heart'),
                          replicates = 3,
                          num_subjects = 5,
                          path = NULL)



cleanEx()
nameEx("tsn_long")
### * tsn_long

flush(stderr()); flush(stdout())

### Name: tsn_long
### Title: Total Sum Normalization (TSN) for Long-Format -Omics Data
### Aliases: tsn_long

### ** Examples

## Not run: 
##D # Basic usage
##D norm_df <- tsn_long(df, 
##D                     sample_col = "SampleID", 
##D                     compound_col = "Metabolite",
##D                     value_col = "Value")
##D 
##D # With explicit metadata columns
##D norm_df <- tsn_long(df,
##D                     sample_col = "SampleID",
##D                     compound_col = "Metabolite", 
##D                     value_col = "Value",
##D                     meta_cols = c("Group", "Timepoint", "Condition"))
## End(Not run)




### * <FOOTER>
###
cleanEx()
options(digits = 7L)
base::cat("Time elapsed: ", proc.time() - base::get("ptime", pos = 'CheckExEnv'),"\n")
grDevices::dev.off()
###
### Local variables: ***
### mode: outline-minor ***
### outline-regexp: "\\(> \\)?### [*]+" ***
### End: ***
quit('no')
