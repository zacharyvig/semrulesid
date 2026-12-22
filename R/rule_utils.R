#' Check recursion using Depth-First Search algorithm
#' @param partable A lavaan parameter table
#' @param start A character vector of variable names from which to start the
#'              algorithm.
#' @return A logical value indicating whether the model is recursive (TRUE) or
#' not (FALSE).
#' @keywords internal
check_recursion <- function(partable, start) {
  if (!is.character(start)) {
    id_stop(gettext("start= must be a character vector."), internal = TRUE)
  }

  # regressions
  regs <- subset(partable, op == "~" & free > 0)
  ds_full <- split(regs$lhs, regs$rhs)

  loop <- function(start, tally) {
    tally <- c(tally, start)
    ds <- ds_full[[start]]
    if (length(ds)) {
      for (var in ds) {
        if (var %in% tally) {
          return(FALSE)
        } else {
          out <- loop(var, tally)
          if (isFALSE(out)) {
            return(FALSE)
          }
        }
      }
    }
    return(TRUE)
  }

  for (var in start) {
    out <- loop(var, tally = c())
    if (isFALSE(out)) {
      return(FALSE)
    }
  }

  return(TRUE)
  
}

#' Convert a SEM into a Confirmatory Factor Analysis for the two-step rule
#' @param partable A lavaan parameter table
#' @return A lavaan parameter table that has been converted to a CFA model.
#' @noRd
sem_to_cfa <- function(partable) {
  vars <- get_partable_vars(partable, c("lv", "ov"))
  lv_regs <- with(
    partable,
    (op == "~" | op == "<~") & (lhs %in% vars$lv | rhs %in% vars$lv)
  )
  # replace directional arrows with double-sided ones
  partable$op[lv_regs] <- "~~"
  type <- classify_model(partable)
  if (type != "cfa") {
    id_stop(gettext("sem_to_cfa() failed."), internal = TRUE)
  }
  partable
}

#' Convert a SEM into a Simultaneous Equations Model for the two-step rule
#' @param partable A lavaan parameter table
#' @return A lavaan parameter table that has been converted to a simultaneous
#' equations model.
#' @noRd
sem_to_reg <- function(partable) {
  vars <- get_partable_vars(partable, c("lv", "ov"))
  # first, drop first order indicators
  fo_ind <- with(
    partable,
    unique(rhs[op == "=~" & lhs %in% vars$lv & rhs %in% vars$ov])
  )
   # drop every row involving an indicator (loadings, residual variances,
  # residual covariances, intercepts, ...). The latent variables are then no
  # longer on the left of any "=~", so they are treated as observed.
  partable <- partable[
    !(partable$lhs %in% fo_ind | partable$rhs %in% fo_ind), ,
    drop = FALSE
  ]
  # internal assertion: id2() does not currently support higher-order factors
  if (any(partable$op == "=~")) {
    id_stop(gettext("sem_to_reg() failed: unexpected loadings remain."),
            internal = TRUE)
  }
  # handle causal indicators (for future use)
  partable$op[partable$op == "<~"] <- "~"
  type <- classify_model(partable)
  if (type != "reg") {
    id_stop(gettext("sem_to_reg() failed."), internal = TRUE)
  }
  partable
}

#' Gather identification rules as a list
#'
#' The `semrulesid` package stores identification rule functions internally.
#' This function makes them available to the user as a list.
#'
#' @param rule A character vector specifying the name of the rule as it's
#'        defined in the package. Use "*" to get all rules (or all rules of the
#'        defined model type). Partial matches are acceptable.
#' @param model_type A character vector specifying the model sub-type from which
#'        to get rules. Sub-types include "reg" (simultaneous equations
#'        models/regression models) and "cfa" (confirmatory factor analysis
#'        models). Use "sem" to get rules that apply to all structural equation
#'        models. Use "*" to get all rules in the package.
#'
#' @return A list object with the rule function(s) specified by the user.
#'
#' @examples
#' # Get all rules for a CFA model
#' rules <- get_rules(rule = "*", model_type = "cfa")
#' # Get a specific rule for a SEM model
#' rules <- get_rules(rule = "latent_scaling", model_type = "sem")
#' latent_scaling_rule <- rules[[1]]
#' @export
get_rules <- function(rule = "*", model_type = "*") {
  valid_types <- c("reg", "cfa", "sem")

  if (!is.character(rule) || !length(rule) || anyNA(rule)) {
    id_stop(gettext("rule= must be a non-missing character vector"))
  }

  if (!is.character(model_type) || !length(model_type) || anyNA(model_type)) {
    id_stop(gettext("model_type= must be a non-missing character vector"))
  }

  if (any(model_type %in% c("*", "all"))) {
    model_type <- valid_types
  }

  if (!all(model_type %in% valid_types)) {
    id_stop(gettext("Unknown model type"))
  }

  rules <- mget(
    get_rule_names(),
    envir = asNamespace("semrulesid"),
    mode = "function"
  )

  # Keep rules applicable to one or more requested model types.
  rules <- rules[vapply(
    rules,
    function(x) any(model_type %in% attr(x, "metadata")$applies_to),
    logical(1)
  )]

  # Keep requested rules, unless "*" or "all" was requested.
  if (!any(rule %in% c("*", "all"))) {
    rules <- rules[vapply(
      names(rules),
      function(x) any(grepl(rule, x)),
      logical(1)
    )]
  }

  if (!length(rules)) {
    id_stop(gettext("No matching rules found"))
  }

  rules
}

# internal function for extracting rule function names
#' @noRd
get_rule_names <- function() {
  ns <- asNamespace("semrulesid")
  objs <- ls(envir = ns, all.names = TRUE)
  out <- grep("^rule_", objs, value = TRUE)
  unname(c(out, recursive = TRUE))
}

# internal function for retrieving a rule output function for a specific rule
# rule metadata is fixed at the time of function creation
#' @noRd
get_output_fn <- function(metadata) {
  force(metadata)
  function(pass, msgs = NA_character_, cond = c("N", "S", "NS", NA_character_), ...) {
    build_rule_out(
      metadata = metadata,
      pass = pass,
      msgs = msgs,
      cond = cond
    )
  }
}

# internal function for building rule output lists
#' @noRd
build_rule_out <- function(metadata, pass, msgs = NA_character_,
                           cond = c("N", "S", "NS", NA_character_)) {
  cond <- match.arg(cond)
  msgs <- if (isTRUE(pass) || any(!is.na(msgs))) msgs else NA_character_
  list(
    metadata = metadata,
    pass = pass,
    msgs = msgs,
    cond = cond
  )
}

# internal function to get certain variables from a lavaan parameter table
#' @noRd
get_partable_vars <- function(partable, vars, var_names = NA) {
  lavpta <- lavaan::lav_partable_attributes(partable)
  vnames <- lavpta$vnames
  if (lavpta$nblocks > 1) {
    id_stop(gettext("This function currently only supports single-block models."))
  }
  # tally variables assuming one block
  out <- lapply(vars, function(var) {
    vnames[[var]][[1]]
  })
  if (!all(is.na(var_names))) {
    names(out) <- var_names
  } else {
    names(out) <- vars
  }
  out
}

# internal function for adding messages to rule output
#' @noRd
add_rule_msgs <- function(msgs = NA_character_, new_msgs, levels = NULL) {
  if (length(msgs) == 1L && is.na(msgs)) {
    msgs <- character(0)
  }
  if (is.null(levels)) {
    levels <- rep(NA_character_, length(new_msgs))
  } else {
    stopifnot(
      all(levels %in% get_rule_level_labels(type = "codes") | is.na(levels))
    )
  }
  stopifnot(length(new_msgs) == length(levels))
  # level_labels <- c(
  #   "1" = "Not applicable",
  #   "2" = "Rule not satisfied",
  #   "3" = "Identification failure!"
  # )
  # new_msgs <- ifelse(
  #   is.na(levels),
  #   new_msgs,
  #   sprintf("[%s] %s", level_labels[as.character(levels)], new_msgs)
  # )
  names(new_msgs) <- levels
  out <- c(msgs[!is.na(msgs)], new_msgs)
  out
}

# More advanced version of lavaan::lav_partable_npar() that
# accounts for equality constraints
#' @noRd
get_ntheta <- function(partable) {
  # select rows with free parameters
  free_rows <- partable$free > 0
  # extract user-supplied labels (matching ones indicate equality constraints)
  keys <- partable$label[free_rows]
  # select internal labels for remaining parameters
  na_key_plabels <- partable$plabel[free_rows][is.na(keys) | keys == ""]
  # fill in missing keys with internal labels
  keys[is.na(keys) | keys == ""] <- na_key_plabels
  # count unique keys only--user supplied equalities are not double-counted
  length(unique(keys))
}

# wrapper for lavaan::lav_partable_ndat() in case it ever needs to be modified
#' @noRd
get_ndata <- function(partable) {
  lavaan::lav_partable_ndat(partable)
}

# internal function for ordering rules in id() output
#' @noRd
order_rules <- function(rule_names) {
  # preferred order is to start with ntheta, scaling, and all sem rules
  ntheta_rule <- grep("ntheta", rule_names, value = TRUE)
  scaling_rule <- grep("scaling", rule_names, value = TRUE)
  sem_rules <- grep("_sem", rule_names, value = TRUE)
  rule_names_ord <- c(
    ntheta_rule,
    scaling_rule,
    setdiff(sem_rules, c(ntheta_rule, scaling_rule)),
    setdiff(rule_names, sem_rules)
  )
  rule_names_ord
}

# internal function for checking if an object is a lavaan parameter table
#' @noRd
is_lavaan_partable <- function(x) {
   is.list(x) && !is.null(x$lhs) && is.null(x$mod.idx)
}

# internal function for getting rule level labels globally
#' @noRd
get_rule_level_labels <- function(type = c("codes", "labels", "order")) {
  type <- match.arg(type)
  codes <- c(
    "not_applicable",
    "suff_cond_not_satisfied",
    "identification_failure"
  )
  if (type == "codes") {
    return(codes)
  } else if (type == "labels") {
    labs <- c(
      "Rule not applicable to this model specification",
      "Sufficient condition not satisfied",
      "Identification failure"
    )
    names(labs) <- codes
    return(labs)
  } else if (type == "order") {
    # order of severity for rule levels
    ord <- c(
      "identification_failure" = 1,
      "suff_cond_not_satisfied" = 2,
      "not_applicable" = 3
    )
    return(ord)
  }
}

#' Check if a partable has higher-order factors
#' @noRd
has_higher_order <- function(partable) {
  vars <- get_partable_vars(partable, "lv")
  any(partable$op == "=~" & partable$rhs %in% vars$lv)
}

#' Check if any indicators are used in regressions
#' @noRd
has_ind_reg <- function(partable) {
  vars <- get_partable_vars(partable, c("lv", "ov"))
  ind <- with(
    partable,
    unique(rhs[op == "=~" & lhs %in% vars$lv & rhs %in% vars$ov])
  )
  reg <- partable$op %in% c("~", "<~")
  ind.reg <- intersect(ind, c(partable$lhs[reg], partable$rhs[reg]))
  length(ind.reg) > 0
}

#' Check if any indicators are used in structural equations
#' @noRd
has_ind_struc <- function(partable) {
  vars <- get_partable_vars(partable, c("lv", "ov"))
  ind <- with(
    partable,
    unique(rhs[op == "=~" & lhs %in% vars$lv & rhs %in% vars$ov])
  )
  lhs.ind <- partable$lhs %in% ind
  rhs.ind <- partable$rhs %in% ind
  # regressions with an indicator on either side
  reg <- partable$op %in% c("~", "<~") & (lhs.ind | rhs.ind)
  # covariances between an indicator and a non-indicator
  # xor excludes y1 ~~ y1 and y1 ~~ y2 when both are indicators
  # this keeps indicator measurement error covariances
  cov <- partable$op == "~~" & xor(lhs.ind, rhs.ind)
  any(reg | cov)
}