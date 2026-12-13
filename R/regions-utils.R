# Source file: regions-utils.R
#
# GPL-3 License
#
# Copyright (C) 2019-2026 Victor Ordu.

# Internal functions for regions.R
globalVariables("states_nigeria")

## Provides some uniformity in the messaging b/w States & LGAs
.warn_on_misspelling <- function(region.type) {
  region.type <- match.arg(region.type, c("state", "lga"))
  regionstr <- switch(
    region.type, 
    state = "a State", 
    lga = "an LGA"
  )
  cli::cli_warn("One or more items is not {regionstr}. Spelling error?")
}




# For States ----
get_all_states <- function(named = TRUE)
{
  stopifnot(exprs = {
    length(named) == 1L
    is.logical(named)
    !is.na(named)
  })
  data("states_nigeria", package = "naijR", envir = environment())
  states.by.zone <- split(states_nigeria$state, states_nigeria$gpz)
  if (!named) {
    s <- unlist(states.by.zone, use.names = FALSE)
    return(sort(s))
  }
  names(states.by.zone) <- sub("\\.state", "", names(states.by.zone))
  states.by.zone
}



# Subsets the table of LGAs, returning a data frame 
# with rows filtered by only the given LGAs
.subset_states_by_lga <- function(l)
{
  stopifnot(is.character(l))
  with(lgas_nigeria, state[lga %in% l])
}




.list_states_by_lga <- function(l)
{
  stopifnot(all(is_lga(l)))
  ss <- lapply(l, .subset_states_by_lga)
  names(ss) <- l
  ss
}




# Notifies the user on the use of the word "Abuja"
.fix_abuja_mentions <- function(x) {
  abujas <- which(x == "Abuja")
  num.abuja <- length(abujas)
  if (num.abuja) {
    cli_warn(
      "'Abuja' in position(s) {paste(abujas, collapse = ', ')}
        is not a State. Use 'Federal Capital Territory' or 'FCT'"
    )
  }
  if (!num.abuja || sum(!is_state(x)) > num.abuja) {
    .warn_on_misspelling('state')
  }
  x
}




# For LGAs ----
# Do not warn if this function is used inside a call to `fix_region`
.is_nested_fix_dont_warn <- function() {
  check_nesting_func <- function(funcall) {
    funs <- as.list(funcall)
    any(c("fix_region", "disambiguate_lga") %in% funs)
  }
  found <- vapply(sys.calls(), check_nesting_func, logical(1))
  any(found)
}




.all_are_not_lgas <- function(x) {
  stopifnot(is.character(x))
  sum(.bools_partial_lga_matches(x)) == 0L
}




.has_misspelt_lgas <- function(x) {
  stopifnot(is.character(x))
  matches <- .bools_exact_lga_matches(x)
  if (.all_are_not_lgas(x)) {
    return(FALSE)
  }
  sum(matches) < length(x)
}




.bools_exact_lga_matches <- function(x) {
  stopifnot(is.character(x))
  grepl(.lgas_regex(x), lgas())
}




.bools_partial_lga_matches <- function(x) {
  stopifnot(is.character(x))
  agrepl(.lgas_regex(x),
         lgas(),
         fixed = FALSE,
         max.distance = .defaultDistance())
}



# Sets the Levenshtein distance being used package-wide for functions that
# carry out partial matching
.defaultDistance <- function() {1L}



.lgas_regex <- function(x) {
  stopifnot(is.character(x))
  paste0("^", paste(x, collapse = "|"), "$")
}




## Returns those LGAs that share names with their State or, in other words,
## States that are also the names of LGAs e.g. Bauchi, Ekiti
lgas_like_states <- function()
{
  ll <- unclass(lgas())
  statelike <- which(is_state(ll))
  unique(ll[statelike])
}




# For messages ----
# Checks whether a logical argument is correctly passed
assert_logical_arg <- function(arg) {
  argname <- deparse(substitute(arg))
  if (!is.logical(arg) || is.na(arg)) {
    cli_abort("'{argname}' should be TRUE/FALSE")
  }
}
