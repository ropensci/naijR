# Source file: regions-utils.R
#
# GPL-3 License
#
# Copyright (C) 2019-2026 Victor Ordu.

# Internal functions for regions.R
globalVariables("states_nigeria")

## Provides some uniformity in the messaging b/w States & LGAs
#' @importFrom rlang arg_match0
.warn_on_misspelling <- function(region.type) {
  region.type <- arg_match0(region.type, c("state", "lga"))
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
#' @importFrom cli cli_warn
.fix_abuja_mentions <- function(x) {
  abj_idx <- which(x == "Abuja")
  num.abuja <- length(abj_idx)
  if (num.abuja) {
    cli_warn(
      "'Abuja' in position(s) {paste(abj_idx, collapse = ', ')}
        is not a State. Use 'Federal Capital Territory' or 'FCT'"
    )
  }
  if (!num.abuja || sum(!is_state(x)) > num.abuja) {
    .warn_on_misspelling('state')
  }
  x
}




# For LGAs ----
# Checks the validity of the `region` supplied to `lgas` constructor. If it is
# a factor, the object is coerced to a character vector, which is the desired
# type. Otherwise, an error is signaled.
#' @importFrom rlang are_na
#' @importFrom rlang is_character
.valid_region_arg <- function(arg) {
  if (is_character(arg)) {
    if (all(are_na(arg)) && length(arg) > 1L) {
      arg <- arg[1]
    }
    return(arg)
  }
  if (is.factor(arg)) {
      return(as.character(arg))
  }
  cli_abort("Expected an object of type 'character'")
}




.assert_lga_state_synonyms <- function(x) {
  nosynonym <- !(x %in% lgas_like_states())
  if (any(nosynonym)) {
    nouns <- paste(x[nosynonym], collapse = ", ")
    verb <- sprintf(ngettext(sum(nosynonym), "is %s", "are %ss"), "no LGA")
    cli_abort("There {verb} {nouns} sharing State names")
  }
}




.lga_shared_by_states <- function(x) {
  state_by_lga <- .list_states_by_lga(x)
  state_by_lga.names <- names(state_by_lga)
  num_states <- vapply(state_by_lga, length, integer(1))
  if (any(num_states > 1L)) {
    multi <- which(num_states > 1L)
    for (elem in multi) {
      statenames <- state_by_lga[[elem]]
      nm <- state_by_lga.names[elem]
      statetxt <- paste(statenames, collapse = ", ")
      cli_warn("'{nm}' LGA is found in {length(statenames)} States: {statetxt}")
    }
  }
  state_by_lga.names
}




# Used as a mapping function within `lgas()`
.extract_state_lgas <- function(states, mydata) {
  index <- mydata$state %in% states
  mydata$lga[index]
}




# Make a list of States with their corresponding LGAs, or just an atomic vector
# if only a single State's name is used
#' @importFrom rlang is_string
.list_lga_by_states <- function(states) {
  lst <- lapply(states, .extract_state_lgas, mydata = lgas_nigeria)
  names(lst) <- states
  if (is_string(states)) {
    lst <- unname(unlist(lst))
  }
  lst
}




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




# Sort the LGAs (including those that are elements of a list)
# For a list, also sort its names
#' @importFrom rlang is_null
.sort_lgas <- function(x, state = NULL) {
  if (inherits(x, "list")) {
    x <-  lapply(x, sort)
    return(x[sort(names(x))])
  }
  if (is_null(state)) {
    return(x)
  }
  sort(x)
}




# For messages ----
# Checks whether a logical argument is correctly passed
assert_logical_arg <- function(arg) {
  argname <- deparse(substitute(arg))
  if (!is.logical(arg) || is.na(arg)) {
    cli_abort("'{argname}' should be TRUE/FALSE")
  }
}
