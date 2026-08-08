# predicates.R
#

# predicates for individual objects
#
# these predicates test properties of individual objects directly and
# avoid assumptions about any data structure hierarchy might exist
#

is_draws_df <- function(x) inherits(x,"draws_df")
is_draws_summary <- function(x) inherits(x,"draws_summary")

is_mcmc_list <- function(x) inherits(x,"mcmc.list")
is_waic <- function(x) inherits(x,"waicNimbleList")
is_mcmc_matrix <- function(x) coda::is.mcmc(x)
is_samples_matrix <- function(x) is.matrix(x) && !is_summary_matrix(x) && !is_mcmc_matrix(x)
is_summary_matrix <- function(x) is.matrix(x) && "Mean" %in% colnames(x)
is_summary_mcmc <- function(x) inherits(x,"summary.mcmc")


# predicates for hierarchical objects
#
# these predicates test properties of hierarchical objects, e.g., lists
#

list_has_chain1 <- function(x) (is.list(x) || is_mcmc_list(x)) && "chain1" %in% attributes(x)$names
list_has_samples <- function(x) is.list(x) && "samples" %in% attributes(x)$names
list_has_summary <- function(x) is.list(x) && "summary" %in% attributes(x)$names
list_has_waic <- function(x) is.list(x) && "WAIC" %in% attributes(x)$names && is_waic(x$WAIC)

list_samples_is_list <- function(x) list_has_samples(x) && is.list(x$samples)
list_samples_is_mcmc_list <- function(x) list_has_samples(x) && is_mcmc_list(x$samples)
list_samples_is_matrix <- function(x) list_has_samples(x) && is.matrix(x$samples)
list_samples_is_mcmc_matrix <- function(x) list_has_samples(x) && is_mcmc_matrix(x$samples)
list_samples_is_samples_matrix <- function(x) list_has_samples(x) && is_samples_matrix(x$samples)

list_chain1_is_mcmc_matrix <- function(x) list_has_chain1(x) && is_mcmc_matrix(x$chain1)
list_chain1_is_samples_matrix <- function(x) list_has_chain1(x) && is_samples_matrix(x$chain1)
list_chain1_is_summary_matrix <- function(x) list_has_chain1(x) && is_summary_matrix(x$chain1)
