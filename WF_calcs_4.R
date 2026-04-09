# ==============================================================================
# FILE: WF_calcs.R
# PURPOSE: Core period-by-period calculation engine for the waterfall.
#
# DESIGN GOALS
# 1. Keep the code easy for another developer to step into.
# 2. Keep business logic close to the corresponding waterfall section.
# 3. Preserve optional-parameter behavior (trustSvcFee, seriesSvcFee,
#    resAcct, minTransPct, etc.).
# 4. Use a single mutable "state" object inside wf_calcs() so developers
#    can add XLS-matching calculations without having to manage many local
#    variables and write-back paths.
#
# ARCHITECTURE
#   a) Validate shell/parameter harmony
#   b) Build a calculation state object from wfShell
#   c) Run vectorized pre-calculations
#   d) Run one step function per waterfall section, by period
#   e) Write the state back into wfShell
# ==============================================================================

# --- WATERFALL STEP DISPATCHER ---
# This ensures that if the user moves a waterfall ledger "block", the math follows.
# Concept:
#    input: one series, one block, one available cash amount
#    output: updated state + remaining cash
#    rule: block math lives in FC_ledgers, summary writes go to Waterfall
execute_waterfall_block <- function(state, i, series_name, block_name, available_cash) {
  target_mat <- state$fc_ledgers[[series_name]][[block_name]]
  
  # If the shell has no place for this block, skip it.
  if (is.null(target_mat)) {
    return(list(state = state, remaining_cash = available_cash))
  }
  
  # Placeholder for later reserve-account logic
  # if (block_name == "Reserve_account") {
  #   return(run_reserve_block(state, i, series_name, block_name, available_cash))
  # }
  
  # Placeholder for later note chargeoff logic
  # if (grepl("note_chargeoffs$", block_name)) {
  #   return(run_note_chargeoff_block(state, i, series_name, block_name, available_cash))
  # }
  
  if (block_name == "Series_Servicing_Fee") {
    due_amt <- get_series_svc_fee_due(state, i, series_name)
    return(run_standard_fc_block(state, i, series_name, block_name, available_cash, due_amt))
  }
  
  if (grepl("interest$", block_name)) {
    due_amt <- get_interest_due(state, i, series_name, block_name)
    return(run_standard_fc_block(state, i, series_name, block_name, available_cash, due_amt))
  }
  
  if (grepl("asset_chargeoffs$", block_name)) {
    due_amt <- target_mat[i, "Due"]
    return(run_standard_fc_block(state, i, series_name, block_name, available_cash, due_amt))
  }
  
  return(list(state = state, remaining_cash = available_cash))
}


# ------------------------------------------------------------------------------
# HELPER: Apply standard fee-ledger 
# ------------------------------------------------------------------------------
# Purpose:
#   Pay as much of a given "due" amount as possible using available cash,
#   then populate the standard ledger columns used by build_WF_ledger().
#
# Cash flow per ledger:
#    - Pay current due from inflow
#    - Use leftover inflow to pay prior cumulative short
#    - Apply RA / RPC support if applicable
#    - Compute new cumulative short
#    - Carry remaining cash out
# ------------------------------------------------------------------------------
apply_fee_step <- function(mat, i, inflow, due, available_cash,
                           ra_draw = 0, rpc_draw = 0) {
  
  prior_cum_short <- if (i == 1) 0 else mat[i - 1, "Cum_short"]
  
  # Pay current-period due from inflow
  due_paid <- min(available_cash, due)
  cash_after_current <- available_cash - due_paid
  due_short <- due - due_paid
  
  # Then use any remaining inflow to pay prior cumulative short
  cum_short_paid <- min(cash_after_current, prior_cum_short)
  cash_after_cum <- cash_after_current - cum_short_paid
  
  # Update cumulative short
  cum_short <- prior_cum_short + due_short - cum_short_paid - ra_draw - rpc_draw
  
  mat[i, "Inflow"]         <- inflow
  mat[i, "Due"]            <- due
  mat[i, "Due_paid"]       <- due_paid
  mat[i, "Due_short"]      <- due_short
  mat[i, "RA_draw"]        <- ra_draw
  mat[i, "RPC_draw"]       <- rpc_draw
  mat[i, "Cum_short_paid"] <- cum_short_paid
  mat[i, "Cum_short"]      <- cum_short
  mat[i, "Outflow"]        <- cash_after_cum
  
  list(
    mat = mat,
    paid = due_paid,
    current_cash = cash_after_cum
  )
}

# Below helper to determine payment rights since not all FC_ledgers elements
# may access Reserve Account (RA) and Reallocated Principal Collections (RPC)
get_block_payment_rights <- function(state, series_name, block_name) {
  
  rights <- list(
    allow_ra  = FALSE,
    allow_rpc = FALSE
  )
  
  if (block_name == "Series_Servicing_Fee") {
    return(rights)
  }
  
  if (grepl("asset_chargeoffs", block_name, fixed = TRUE)) {
    return(rights)
  }
  
  if (grepl("interest", block_name)) {
    # placeholder for later resAcct class-rights logic
    rights$allow_ra  <- FALSE
    rights$allow_rpc <- FALSE
    return(rights)
  }
  
  rights
}

# Handler for all standard FC-ledger blocks (such servicing fee, interest)
run_standard_fc_block <- function(state, i, series_name, block_name, available_cash, due_amt) {
  rights <- get_block_payment_rights(state, series_name, block_name)
  target_mat <- state$fc_ledgers[[series_name]][[block_name]]
  
  ra_draw  <- 0
  rpc_draw <- 0
  
  # later:
  # if (rights$allow_ra)  { ... }
  # if (rights$allow_rpc) { ... }
  
  res <- apply_fee_step(
    mat            = target_mat,
    i              = i,
    inflow         = available_cash,
    due            = due_amt,
    available_cash = available_cash,
    ra_draw        = ra_draw,
    rpc_draw       = rpc_draw
  )
  
  state$fc_ledgers[[series_name]][[block_name]] <- res$mat
  paid_total <- res$mat[i, "Due_paid"] + res$mat[i, "Cum_short_paid"]
  state$waterfall_summary[[series_name]][i, paste0(block_name, "_paid")] <- paid_total
  
  list(state = state, remaining_cash = res$current_cash)
}

# ------------------------------------------------------------------------------
# HELPER: Allocate a total amount across series using a percentage row
# ------------------------------------------------------------------------------
# Purpose:
#   Reusable allocator for matrix rows such as:
#   - Series servicing fee allocation
#   - Finance charge allocation
#   - Chargeoff allocation
#   - Principal allocation
#
# Arguments:
#   mat         Matrix being populated
#   i           Period / row index
#   amount      Total amount to allocate
#   pct_row     Named numeric row/vector of percentages
#   target_cols Columns that should receive the allocated amounts
#   source_col  Optional column that stores the driver amount
#   plug_col    Optional balancing / transferor column
#   use_plug    Whether the plug column should absorb the residual
# ------------------------------------------------------------------------------
allocate_by_pct <- function(mat, i, amount, pct_row, target_cols,
                            source_col = NULL, plug_col = NULL, use_plug = FALSE) {

  # Record the driving amount if that ledger has a dedicated source column.
  if (!is.null(source_col) && source_col %in% colnames(mat)) {
    mat[i, source_col] <- amount
  }

  # Guard against empty target sets. This makes the helper safe even if a
  # downstream structure is optional or temporarily incomplete during development.
  if (length(target_cols) > 0) {
    mat[i, target_cols] <- amount * pct_row[target_cols]
  }

  # Optional transferor / plug handling for balancing residual amounts.
  if (use_plug && !is.null(plug_col) && plug_col %in% colnames(mat)) {
    alloc_total <- if (length(target_cols) > 0) {
      sum(mat[i, target_cols], na.rm = TRUE)
    } else {
      0
    }
    mat[i, plug_col] <- max(0, amount - alloc_total)
  }

  return(mat)
}


# ------------------------------------------------------------------------------
# HELPER: Build the mutable calculation state from wfShell
# ------------------------------------------------------------------------------
# Purpose:
#   Centralize the extraction of matrices, flags, parameters, metadata,
#   and reusable lookup structures.
#
# Why this matters:
#   Future developers adding XLS-matching math should be able to work off
#   a single state object rather than juggling many local variables.
# ------------------------------------------------------------------------------
build_calc_state <- function(wfShell) {
  
  params        <- wfShell$Params
  metadata      <- wfShell$Metadata
  alloc         <- wfShell$Alloc
  
  # Optional parameters captured by wf_shell_build(..., ...)
  resAcct       <- params$resAcct
  trustSvcFee   <- params$trustSvcFee
  seriesSvcFee  <- params$seriesSvcFee
  minTransPct   <- params$minTransPct
  liab_type     <- params$liabType
  
  # Feature-detection from the shell itself.
  has_tsf <- "Trust_svc_fee" %in% names(alloc)
  
  # Reserve-account presence is optional.
  reserve_aliases <- c(
    "reserve_account", "rsv_account", "rsv_acct", "reserve_acct", "res_acct"
  )
  
  has_reserve_input <- !is.null(resAcct)
  has_reserve_block <- any(vapply(names(wfShell$FC_ledgers), function(series_nm) {
    any(tolower(names(wfShell$FC_ledgers[[series_nm]])) %in% reserve_aliases)
  }, logical(1)))
  
  # Core dimensions
  n         <- nrow(alloc$Asset_pool)
  series_df <- metadata$series_table
  series_names <- get_series_names(series_df)
  
  state <- list(
    params   = params,
    metadata = metadata,
    
    # Optional parameters / flags
    liab_type    = liab_type,
    resAcct      = resAcct,
    trustSvcFee  = trustSvcFee,
    seriesSvcFee = seriesSvcFee,
    minTransPct  = minTransPct,
    has_tsf      = has_tsf,
    
    # Dimensions / identifiers
    n                = n,
    series_names     = series_names,
    plug_col         = "Transferor",
    waterfall_logic  = metadata$fc_logic,
    has_reserve_input = has_reserve_input,
    has_reserve_block = has_reserve_block,
    
    # Top-level work surfaces
    pool_alloc            = alloc$Asset_pool,
    issuance_alloc        = alloc$Issuance,
    fc_alloc              = alloc$FC,
    co_alloc              = alloc$CO,
    prin_alloc            = alloc$Prin,
    transferor_alloc      = alloc$Transferor,
    intraseries_float_pct = wfShell$Intraseries_float_pct,
    waterfall_summary     = wfShell$Waterfall,
    fc_ledgers            = wfShell$FC_ledgers,
    prin_ledgers          = wfShell$Prin_ledgers,
    period                = wfShell$Period,
    xs                    = wfShell$XS,
    
    # Optional work surfaces
    tsf = if (has_tsf) alloc$Trust_svc_fee else NULL,
    
    # Mutable per-run items
    current_cash = NULL
  )
  
  # Identify actual series columns in allocation matrices
  non_series_cols <- c(
    "Total_svc_fee", "FC_collections", "Prin_collections", "Chargeoffs",
    "Transferor", "Total"
  )
  
  state$fc_series   <- colnames(state$fc_alloc)[!(colnames(state$fc_alloc) %in% non_series_cols)]
  state$co_series   <- colnames(state$co_alloc)[!(colnames(state$co_alloc) %in% non_series_cols)]
  state$prin_series <- colnames(state$prin_alloc)[!(colnames(state$prin_alloc) %in% non_series_cols)]
  
  state$plug_in_fc   <- state$plug_col %in% colnames(state$fc_alloc)
  state$plug_in_co   <- state$plug_col %in% colnames(state$co_alloc)
  state$plug_in_prin <- state$plug_col %in% colnames(state$prin_alloc)
  
  # Metadata lookups
  state$issue_periods <- setNames(
    as.numeric(as.character(unlist(series_df["Issuance period", ]))),
    series_names
  )
  
  state$issue_amounts <- setNames(
    as.numeric(as.character(unlist(series_df["Target issuance amount", ]))),
    series_names
  )
  
  state$sched_am <- setNames(
    as.numeric(as.character(unlist(series_df["Scheduled amort period", ]))),
    series_names
  )
  
  state$xs_trigger <- setNames(
    as.numeric(as.character(unlist(series_df["Average XS trigger", ]))),
    series_names
  )
  
  state$legal_final <- legal_final
  if (!is.null(params$test_legal_final)) {
    state$legal_final[names(params$test_legal_final)] <- params$test_legal_final
  }
  
  state$terminal_mo <- terminal_mo
  state$rates <- rates
  
  # Pre-group issuing series by period
  state$series_by_period <- vector("list", state$n)
  for (s in series_names) {
    per <- state$issue_periods[s]
    if (!is.na(per) && per >= 1 && per <= state$n) {
      state$series_by_period[[per]] <- c(state$series_by_period[[per]], s)
    }
  }
  
  state$valid_issuance_cols <- intersect(series_names, colnames(state$issuance_alloc))
  
  # Allocation percentage matrices
  float_pct_list <- sapply(series_names, function(s) {
    alloc$Pct[[s]][, "Floating_alloc"]
  }, simplify = FALSE)
  
  state$float_pct_mat <- do.call(cbind, float_pct_list)
  colnames(state$float_pct_mat) <- series_names
  
  prin_pct_list <- sapply(series_names, function(s) {
    alloc$Pct[[s]][, "Prin_alloc"]
  }, simplify = FALSE)
  
  state$prin_pct_mat <- do.call(cbind, prin_pct_list)
  colnames(state$prin_pct_mat) <- series_names
  
  return(state)
}


# ------------------------------------------------------------------------------
# HELPER: Run vectorized pre-calculations
# ------------------------------------------------------------------------------
# Purpose:
#   Populate any straightforward period-level inputs that can be computed in one
#   shot before entering the month-by-month loop.
#
# This is a great place for future developers to add direct XLS tie-outs that
# do not depend on prior-period state.
# ------------------------------------------------------------------------------
run_precalculations <- function(state) {

  # Trust servicing fee due is based on beginning principal and annual fee rate.
  if (state$has_tsf && !is.null(state$trustSvcFee)) {
    state$tsf[, "Due"] <- state$pool_alloc[, "Begin_principal"] * (state$trustSvcFee / 100 / 12)
  }

  # Direct period-level drivers copied from the pool_alloc.
  state$co_alloc[, "Chargeoffs"]         <- state$pool_alloc[, "Principal_chargeoffs"]
  state$prin_alloc[, "Prin_collections"] <- state$pool_alloc[, "Principal_collections"]

  return(state)
}

# ------------------------------------------------------------------------------
# HELPER: Series Servicing Fee Calculation 
# Business meaning:
#   Calculate servicing fee for each series using floating allocation %.   
# ------------------------------------------------------------------------------
get_series_svc_fee_due <- function(state, i, s) {
  # Logic: series Float_Pct * Begin_Principal * (Rate / 12)
  float_pct <- state$float_pct_mat[i, s]
  begin_prin <- state$pool_alloc[i, "Begin_principal"]
  fee_rate <- state$seriesSvcFee / 100 
  fee_due <- (float_pct * begin_prin * fee_rate) / 12
  return(fee_due)
}

# ------------------------------------------------------------------------------
# HELPER: Interest due calculations for each class within a series 
# ------------------------------------------------------------------------------
get_class_from_interest_block <- function(block_name) {
  sub("_interest$", "", block_name)
}

get_interest_due <- function(state, i, series_name, block_name) {
  class_name <- get_class_from_interest_block(block_name)
  
  prior_end_nominal_bal <- if (i == 1) {
    0
  } else {
    state$prin_ledgers[[series_name]][[class_name]][i - 1, "End_nominal_bal"]
  }
  
  current_principal_advance <- state$prin_ledgers[[series_name]][[class_name]][i, "Principal_advance"]
  
  # Default missing rates to 0
  rate <- 0
  if (!is.null(state$rates) &&
      series_name %in% names(state$rates) &&
      class_name %in% names(state$rates[[series_name]])) {
    rate <- state$rates[[series_name]][[class_name]]
  }
  
  due_amt <- (prior_end_nominal_bal + current_principal_advance) * rate / 12
  
  return(due_amt)
}


# ------------------------------------------------------------------------------
# STEP A: ALL-SERIES ALLOCATIONS for Trust servicing fee 
# ------------------------------------------------------------------------------
# Business meaning:
#   1. Pay trust servicing fee from FC collections.
#
# Why this wrapper helps developers:
#   A future developer can work on "trust servicing fee logic" in one place,
#   instead of hunting around the main loop.
# ------------------------------------------------------------------------------
calc_trust_svc_fee_step <- function(state, i) {
  if (!(state$has_tsf && !is.null(state$trustSvcFee))) {
    return(state)
  }
  
  tsf_step <- apply_fee_step(
    mat            = state$tsf,
    i              = i,
    inflow         = state$pool_alloc[i, "FC_collections"],
    due            = state$tsf[i, "Due"],
    available_cash = state$current_cash
  )
  
  state$tsf          <- tsf_step$mat
  state$current_cash <- tsf_step$current_cash
  
  return(state)
}


# ------------------------------------------------------------------------------
# STEP B: ALL-SERIES ALLOCATIONS for Series issuance amounts
# ------------------------------------------------------------------------------
# Business meaning:
#   Limit current-period issuance to available collateral after applying the
#   minimum transferor requirement and subtracting prior ending investor interest.
#
# This remains fairly explicit because it is a distinct business rule rather
# than a generic repeated posting pattern.
# ------------------------------------------------------------------------------
calc_issuance_step <- function(state, i) {
  prior_end_inv <- if (i == 1) 0 else state$prin_ledgers$Total_Series[i - 1, "End_investor_int"]

  min_trans_pct <- if (is.null(state$minTransPct)) 0 else state$minTransPct
  avail_rate    <- min_trans_pct / 100

  avail_collateral <- max(
    0,
    state$pool_alloc[i, "Begin_principal"] * (1 - avail_rate) - prior_end_inv
  )

  state$issuance_alloc[i, "Avail_collateral"] <- avail_collateral

  # Reset issuance recipient columns for this row to avoid bleed-through.
  if (length(state$valid_issuance_cols) > 0) {
    state$issuance_alloc[i, state$valid_issuance_cols] <- 0
  }

  # Restrict issuing series to columns that actually exist in the shell.
  issuing_series <- intersect(state$series_by_period[[i]], state$valid_issuance_cols)

  if (length(issuing_series) > 0 && avail_collateral > 0) {
    target_issuance <- sum(state$issue_amounts[issuing_series], na.rm = TRUE)

    if (target_issuance > 0) {
      issuance_scaler <- min(1, avail_collateral / target_issuance)
      state$issuance_alloc[i, issuing_series] <- state$issue_amounts[issuing_series] * issuance_scaler
    }
  }

  return(state)
}


# ------------------------------------------------------------------------------
# STEP C: ALL-SERIES ALLOCATIONS for asset pool finance charge collections
# ------------------------------------------------------------------------------
# Business meaning:
#   Allocate remaining FC collections (after trust fees) across series using
#   the floating allocation percentages.
# ------------------------------------------------------------------------------
calc_fc_alloc_step <- function(state, i) {
  state$fc_alloc <- allocate_by_pct(
    mat         = state$fc_alloc,
    i           = i,
    amount      = state$current_cash,
    pct_row     = state$float_pct_mat[i, ],
    target_cols = state$fc_series,
    source_col  = "FC_collections",
    plug_col    = state$plug_col,
    use_plug    = state$plug_in_fc
  )
  return(state)
}


# ------------------------------------------------------------------------------
# STEP D ALL-SERIES ALLOCATIONS: for asset pool chargeoffs
# ------------------------------------------------------------------------------
# Business meaning:
#   Allocate principal chargeoffs across series using the floating allocation
#   percentages.
# ------------------------------------------------------------------------------
calc_co_alloc_step <- function(state, i, target_block = NULL) {
  
  # 1. Existing Series-level allocation
  state$co_alloc <- allocate_by_pct(
    mat         = state$co_alloc,
    i           = i,
    amount      = state$co_alloc[i, "Chargeoffs"],
    pct_row     = state$float_pct_mat[i, ],
    target_cols = state$co_series,
    source_col  = "Chargeoffs",
    plug_col    = state$plug_col,
    use_plug    = state$plug_in_co
  )
  
  # 2. Write to the specific malleable block
  if (!is.null(target_block)) {
    for (s in state$series_names) {
      series_co_amt <- state$co_alloc[i, s]
      
      # Write the amount to the "Paid" or "Applied" column of that specific block
      state$fc_ledgers[[s]][[target_block]][i, "FC_paid"] <- series_co_amt
    }
  }
  
  return(state)
}


# ------------------------------------------------------------------------------
# STEP E: ALL-SERIES ALLOCATIONS for asset pool principal collections
# ------------------------------------------------------------------------------
# Business meaning:
#   Allocate principal collections across series using the principal allocation
#   percentages.
# ------------------------------------------------------------------------------
calc_prin_alloc_step <- function(state, i) {
  state$prin_alloc <- allocate_by_pct(
    mat         = state$prin_alloc,
    i           = i,
    amount      = state$prin_alloc[i, "Prin_collections"],
    pct_row     = state$prin_pct_mat[i, ],
    target_cols = state$prin_series,
    source_col  = "Prin_collections",
    plug_col    = state$plug_col,
    use_plug    = state$plug_in_prin
  )
  return(state)
}


# ------------------------------------------------------------------------------
# STEP F: Period termination flags
# ------------------------------------------------------------------------------
# Business meaning:
#   Populate the "Terminate" flag on each series Period block.
#
# XLS logic:
#   IF(period < issue_period, "--",
#      IF(OR(period > issue_period + legal_final, period > terminal), "YES", "NO"))
# ------------------------------------------------------------------------------
calc_period_step <- function(state, i) {
  # Values that do not vary by series within the same period
  prev_min_trans_test <- if (i == 1) "-" else state$transferor_alloc[i - 1, "Min_transferor_test"]
  prev_min_prin_test  <- if (i == 1) "-" else state$transferor_alloc[i - 1, "Min_prin_test"]

  for (s in names(state$period)) {
    period_mat    <- state$period[[s]]
    issue_mo      <- state$issue_periods[s]
    legal_f       <- state$legal_final[s]
    xs            <- state$xs_trigger[s]
    xs_avg        <- state$xs[[s]][i, "xs_rate_avg"]
    sched_am      <- state$sched_am[s]

    before_issue  <- i < issue_mo
    terminate_yes <- !before_issue && (i > (issue_mo + legal_f - 1) || i > state$terminal_mo)

    # --- Terminate ---
    terminate_val <- if (before_issue) {
      "--"
    } else if (terminate_yes) {
      "YES"
    } else {
      "NO"
    }

    period_mat[i, "Terminate"] <- terminate_val

    # --- Rapid_am ---
    prev_rapid_am <- if (i == 1) "-" else period_mat[i - 1, "Rapid_am"]

    rapid_val <- if (before_issue || terminate_val == "YES") {
      "--"
    } else if (
      prev_rapid_am == "YES" ||
      xs_avg < xs ||
      prev_min_trans_test == "FAIL" ||
      prev_min_prin_test == "FAIL"
    ) {
      "YES"
    } else {
      "NO"
    }

    period_mat[i, "Rapid_am"] <- rapid_val

    # --- Type ---
    type_val <- if (before_issue || terminate_val == "YES") {
      "--"
    } else if (i >= sched_am || rapid_val == "YES") {
      "AMORT"
    } else {
      "REV"
    }

    period_mat[i, "Type"] <- type_val

    # write updated matrix back once
    state$period[[s]] <- period_mat
  }

  return(state)
}

# ------------------------------------------------------------------------------
# STEP G: Intraseries allocations
# ------------------------------------------------------------------------------
# Business meaning:
#   Within a series, allocate cash flows among classes based on the proportion
#   of their respective outstanding balamnces

calc_intraseries_float_pct_step <- function(state, i) {
  for (s in names(state$intraseries_float_pct)) {
    float_mat   <- state$intraseries_float_pct[[s]]
    prin_s      <- state$prin_ledgers[[s]]
    class_cols  <- setdiff(colnames(float_mat), "Total")
    
    total_denom <- (
      if (i == 1) 0 else prin_s$Total[i - 1, "End_investor_int"]
    ) + prin_s$Total[i, "Principal_advance"]
    
    if (total_denom == 0) {
      float_mat[i, class_cols] <- 0
    } else {
      for (cls in class_cols) {
        numer <- (
          if (i == 1) 0 else prin_s[[cls]][i - 1, "End_investor_int"]
        ) + prin_s[[cls]][i, "Principal_advance"]
        
        float_mat[i, cls] <- numer / total_denom
      }
    }
    
    float_mat[i, "Total"] <- sum(float_mat[i, class_cols], na.rm = TRUE)
    state$intraseries_float_pct[[s]] <- float_mat
  }
  
  return(state)
}

# ------------------------------------------------------------------------------
# HELPER: Write state back into wfShell
# ------------------------------------------------------------------------------
# Purpose:
#   Centralize the final save step so future developers do not have to remember
#   which local objects belong back in which wfShell branches.
# ------------------------------------------------------------------------------
write_state_back <- function(wfShell, state) {
  if (state$has_tsf) {
    wfShell$Alloc$Trust_svc_fee <- state$tsf
  }

  wfShell$Alloc$Issuance         <- state$issuance_alloc
  wfShell$Alloc$FC               <- state$fc_alloc
  wfShell$Alloc$CO               <- state$co_alloc
  wfShell$Alloc$Prin             <- state$prin_alloc
  wfShell$Alloc$Transferor       <- state$transferor_alloc
  wfShell$Period                 <- state$period 
  wfShell$Intraseries_float_pct  <- state$intraseries_float_pct
  wfShell$Waterfall              <- state$waterfall_summary
  wfShell$FC_ledgers             <- state$fc_ledgers
  wfShell$Prin_ledgers           <- state$prin_ledgers
  wfShell$XS                     <- state$xs

  return(wfShell)
}


#' Apply Waterfall Calculations
#'
#' Main calculation engine for the waterfall shell.
#'
#' The function expects a wfShell object produced by wf_shell_build().
#' It extracts a developer-friendly state object, runs vectorized pre-calcs,
#' then performs one waterfall step per period.
#'
#' This state-based structure is intentionally designed to make future
#' XLS-matching calculation insertions easier for other developers.
#'
#' @param wfShell Nested list produced by wf_shell_build().
#' @return Updated wfShell with populated calculation matrices.
wf_calcs <- function(wfShell) {
  start_time <- proc.time()

  # --------------------------------------------------------------------------
  # 1. BUILD A DEVELOPER-FRIENDLY STATE OBJECT
  # --------------------------------------------------------------------------
  state <- build_calc_state(wfShell)

  # --------------------------------------------------------------------------
  # 2. RUN ANY VECTORIZED PRE-CALCULATIONS
  # --------------------------------------------------------------------------
  state <- run_precalculations(state)

  # --------------------------------------------------------------------------
  # 3. MASTER PERIOD LOOP
  # --------------------------------------------------------------------------
  for (i in seq_len(state$n)) {
    state$current_cash <- state$pool_alloc[i, "FC_collections"]
    state <- calc_trust_svc_fee_step(state, i)
    state <- calc_issuance_step(state, i)
    state <- calc_fc_alloc_step(state, i)
    state <- calc_co_alloc_step(state, i)
    state <- calc_prin_alloc_step(state, i)
    state <- calc_intraseries_float_pct_step(state, i)
    state <- calc_period_step(state, i)
    
    for (s in state$series_names) {
      state$waterfall_summary[[s]][i, "FC_coll_allocation"]   <- state$fc_alloc[i, s]
      state$waterfall_summary[[s]][i, "Available_funds"]      <- state$fc_alloc[i, s]
      state$waterfall_summary[[s]][i, "Reserve_acct_surplus"] <- 0
    }
    
    for (s in state$series_names) {
      series_running_cash <- state$waterfall_summary[[s]][i, "FC_coll_allocation"]
      
      for (block_name in state$waterfall_logic[[s]]) {
        res <- execute_waterfall_block(state, i, s, block_name, series_running_cash)
        state <- res$state
        series_running_cash <- res$remaining_cash
        
        if (is.null(series_running_cash)) {
          stop("series_running_cash is NULL after block: ", block_name, " for series: ", s)
        }
      }
      
      # Final remaining cash after all waterfall blocks for this series
      state$waterfall_summary[[s]][i, "Remain_avail_funds"] <- series_running_cash
      
      # Total investor interest paid for this series in this period
      interest_blocks <- state$waterfall_logic[[s]][grepl("interest$", state$waterfall_logic[[s]])]
      
      if (length(interest_blocks) > 0) {
        interest_paid_cols <- paste0(interest_blocks, "_paid")
        state$waterfall_summary[[s]][i, "Total_investor_int_paid"] <-
          sum(state$waterfall_summary[[s]][i, interest_paid_cols], na.rm = TRUE)
      } else {
        state$waterfall_summary[[s]][i, "Total_investor_int_paid"] <- 0
      }
      
      # Total asset chargeoffs paid for this series in this period
      asset_co_blocks <- state$waterfall_logic[[s]][grepl("asset_chargeoffs$", state$waterfall_logic[[s]])]
      
      if (length(asset_co_blocks) > 0) {
        asset_co_paid_cols <- paste0(asset_co_blocks, "_paid")
        state$waterfall_summary[[s]][i, "Total_asset_CO_paid"] <-
          sum(state$waterfall_summary[[s]][i, asset_co_paid_cols], na.rm = TRUE)
      } else {
        state$waterfall_summary[[s]][i, "Total_asset_CO_paid"] <- 0
      }
    }
    
  }

  # --------------------------------------------------------------------------
  # 4. WRITE CALCULATED STATE BACK INTO wfShell
  # --------------------------------------------------------------------------
  wfShell <- write_state_back(wfShell, state)

  elapsed <- proc.time() - start_time
  message(sprintf("Waterfall calculations completed in %.3f seconds.", elapsed["elapsed"]))

  return(wfShell)
}

# ------------------------------------------------------------------------------
# DEVELOPMENT FOOTER
# ------------------------------------------------------------------------------
# This block allows quick interactive testing when the script is sourced into
# an environment where a wfShell object already exists.
if (exists("wfShell")) {
  wfFinal <- wf_calcs(wfShell)
  # print(wfFinal$Alloc[1:9])
}
