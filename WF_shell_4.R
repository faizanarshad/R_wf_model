# ==============================================================================
# FILE: WF_shell.R
# PURPOSE: Scaffolding Builder for the Waterfall Model.
# ==============================================================================
# This script creates the empty "Suitcase" (wfShell) that contains all 
# matrices required for the waterfall math. It preserves the exact nested 
# list structure required by the calculation engine.
# ==============================================================================

# Start performance timer
start_time <- proc.time()

# ==============================================================================
# SECTION 1 - COLUMN SCHEMAS (The Blueprint)
# ==============================================================================
# Centralized definitions to ensure all matrices across all series have 
# identical headers. Edit these vectors to add/remove columns globally.
# ==============================================================================

# Schema for columns in wfShell$Alloc$Pct nested list
alloc_pct_cols <- c("Floating_alloc", "Prin_num", "Prin_alloc")

# Schema for columns in wfShell$Alloc$Transferor nested list
transferor_cols <- c(
  "FC_allocated", "Excess_prin_coll", "Rev_period_reinvest", "Release_rsv_maturity",
  "Purchases", "Series_adv", "Asset_CO_alloc", "Prin_coll_alloc", "End_transferor_int",
  "Min_transferor_int", "Min_transferor_test", "Min_prin", "End_asset_pool",
  "Min_prin_test", "Rsv_release", "FC_offset_CO_to_investor", "RPC", "Adj_end_transferor"
)

# Schema for columns in wfShell$Alloc$Tests nested list
tests_cols <- c(
  "End_asset_pool", "End_interests", "Rsv_release", "FC_offset_investor_CO",
  "RPC", "Asset_liab_test", "Cash_in", "Cash_out", "Cashflow_test"
)

# Schema for columns in wfShell$Period$[series] nested lists
period_cols <- c("Type", "Rapid_am", "Terminate")

# Standard schema for columns in wfShell$FC_ledgers$[series]$[waterfall element] nested lists
FC_ledgers_cols <- c(
  "Inflow",
  "Due",
  "Due_paid",
  "Due_short",
  "RA_draw",
  "RPC_draw",
  "Cum_short_paid",
  "Cum_short",
  "Outflow"
)


# Schema for columns in wfShell$Prin_ledgers$[series]$[class] nested lists
prin_cols <- c(
  "Principal_advance",
  "Asset_CO_allocate",
  "FC_cover_asset_CO",
  "Uncovered_asset_CO",
  "RPC_to_seniors",
  "Cap_shift_to_seniors",
  "FC_cover_note_CO",
  "RPC_from_subs",
  "Prin_allocation",
  "Rsv_release",
  "Investor_amort",
  "End_investor_int",
  "Apply_rsv_to_nom",
  "End_nominal_bal",
  "Check_nom_amort",
  "Int_pmts",
  "Prin_pmts",
  "Cum_note_CO",
  "Total_CF",
  "Prin_num"
)

# Schema for columns in wfShell$XS$[series] nested lists for excess spread
xs_cols <- c("xs_accrued", "xs_rate_1_mo", "xs_rate_avg")


# ==============================================================================
# SECTION 2 - UTILITY FUNCTIONS
# ==============================================================================

#' Build a Zero-Filled Matrix
mat_build <- function(periods, cols) {
  matrix(0, nrow = periods, ncol = length(cols), dimnames = list(NULL, cols))
}

#' Standardize names (Spaces to Underscores)
get_series_names <- function(seriesTbl_1_DF) {
  gsub(" ", "_", names(seriesTbl_1_DF))
}

#' Build dynamic ledger headers for FC elements
build_WF_ledger <- function(element, all_classes = NULL, current_class = NULL, resAcctClasses = NULL) {
  element_lower <- tolower(element)
  reserve_aliases <- c("reserve_account", "rsv_account", "rsv_acct", "reserve_acct", "res_acct", "resacct")
  
  # Special case: Reserve account
  if (!is.null(resAcctClasses) && element_lower %in% reserve_aliases) {
    return(c(
      "Inflow", "Deposit", "Target", "Surplus", "Top_up",
      paste0("Due_Class_", resAcctClasses),
      paste0("Draw_Class_", resAcctClasses),
      "End_balance", "Outflow"
    ))
  }
  
  # Special case: note / investor chargeoffs
  if (grepl("note_chargeoffs$", element_lower) && !is.null(all_classes) && !is.null(current_class)) {
    return(build_inv_co_ledger_cols(current_class, all_classes))
  }
  
  # Default FC Ledger Schema
  FC_ledgers_cols
}


#' Expand the main Waterfall display matrix columns
expand_WF_names <- function(waterfallFCSeries, series_name) {
  opening <- c("FC_coll_allocation", "Reserve_acct_surplus", "Available_funds")
  closing <- c("Remain_avail_funds", "Total_investor_int_paid", "Total_asset_CO_paid")
  
  series_elements <- waterfallFCSeries[[series_name]]
  
  # Keep only payment columns in the summary waterfall
  # Exclude Reserve_account because Reserve_acct_surplus is already tracked separately
  paid_cols <- paste0(series_elements[series_elements != "Reserve_account"], "_paid")
  
  c(opening, paid_cols, closing)
}


# Function that helps build columns for class note chargeoffs under FC_ledgers
# Extract class name from an element like "Class_A_note_chargeoffs"
get_class_from_element <- function(element) {
  sub("_note_chargeoffs$", "", element)
}

# Function that helps build columns for class note chargeoffs under FC_ledgers
# Build dynamic columns for note / investor chargeoff ledgers
build_inv_co_ledger_cols <- function(current_class, all_classes) {
  
  current_idx <- match(current_class, all_classes)
  
  junior_classes <- if (!is.na(current_idx) && current_idx < length(all_classes)) {
    rev(all_classes[(current_idx + 1):length(all_classes)])
  } else {
    character(0)
  }
  
  reduce_cols <- if (length(junior_classes) > 0) {
    paste0("Reduce_", junior_classes)
  } else {
    character(0)
  }
  
  c(
    "Inflow",
    "Begin_investor_CO",
    "Post_RPC_asset_CO",
    reduce_cols,
    "Uncovered_asset_CO",
    "RPC_to_seniors",
    "Capital_to_seniors",
    "Investor_CO",
    "Investor_CO_paid",
    "RA_release",
    "End_investor_CO",
    "Outflow"
  )
}


# ==============================================================================
# SECTION 3 - MAIN SHELL BUILDER
# ==============================================================================

wf_shell_build <- function(
    amortCardsLiab, 
    seriesTbl_1_DF, 
    waterfallPrinSeries, 
    waterfallFCSeries, 
    liabType = "Revolving_01", 
    ...
) {
  
  # --- A. Setup Parameters & Dimensions ---
  opt <- list(...)
  opt$liabType <- liabType
  
  periods <- if (!is.null(opt$periods)) opt$periods else nrow(amortCardsLiab)
  series_names <- get_series_names(seriesTbl_1_DF)
  
  # --- B. The 'Alloc' Branch (Global Data & Summaries) ---
  asset_pool_mat <- as.matrix(amortCardsLiab[1:periods, , drop = FALSE])
  colnames(asset_pool_mat) <- gsub("\\s+", "_", colnames(asset_pool_mat))
  
  # 1. Initialize the list with the EXACT sequence required by Ordering A
  # This ensures the developer sees the matrices in the same order as the XLS rows/tabs.
  alloc_list <- list()
  alloc_list$Asset_pool <- asset_pool_mat
  
  # 2. Insert Fee blocks immediately after the Pool (if parameters are present)
  if (!is.null(opt$trustSvcFee)) {
    alloc_list$Trust_svc_fee <- mat_build(periods, build_WF_ledger("Trust_svc_fee"))
  }
  
  # 3. Continue with the standard Waterfall flow
  alloc_list$Issuance   <- mat_build(periods, c("Avail_collateral", series_names))
  alloc_list$Pct        <- setNames(lapply(c(series_names, "Series_Transferor", "Series_Total"), 
                                           function(x) mat_build(periods, alloc_pct_cols)), 
                                    c(series_names, "Series_Transferor", "Series_Total"))
  
  alloc_list$FC         <- mat_build(periods, c("FC_collections", series_names, "Transferor"))
  alloc_list$CO         <- mat_build(periods, c("Chargeoffs", series_names, "Transferor"))
  alloc_list$Prin       <- mat_build(periods, c("Prin_collections", series_names, "Transferor"))
  alloc_list$Prin_used  <- mat_build(periods, c("Prin_used", series_names, "Transferor"))
  alloc_list$Transferor <- mat_build(periods, transferor_cols)
  alloc_list$Tests      <- mat_build(periods, tests_cols)
  
  # --- C. The 'Intraseries_float_pct' Branch (Series/Class floating pct matrices) ---
  intraseries_float_pct_list <- list()
  
  for (series in series_names) {
    classes <- if (series %in% names(waterfallPrinSeries)) {
      unique(waterfallPrinSeries[[series]]$Class)
    } else character(0)
    
    if (length(classes) > 0) {
      intraseries_float_pct_list[[series]] <- mat_build(periods, c(classes, "Total"))
    }
  }
  
  # --- D. The 'FC_ledgers' Branch (Detailed ledgers for each Series/Element) ---
  fc_list <- list()
  reserve_aliases <- c("reserve_account", "rsv_account", "rsv_acct", "reserve_acct", "res_acct", "resacct")
  
  for (series in series_names) {
    fc_list[[series]] <- list()
    
    # Classes for this series from waterfallPrinSeries
    series_classes <- if (series %in% names(waterfallPrinSeries)) {
      unique(waterfallPrinSeries[[series]]$Class)
    } else {
      character(0)
    }
    
    for (element in waterfallFCSeries[[series]]) {
      if (is.null(opt$resAcct) && tolower(element) %in% reserve_aliases) next
      
      res_classes <- if (!is.null(opt$resAcct)) opt$resAcct[[series]]$Classes else NULL
      current_class <- if (grepl("note_chargeoffs$", tolower(element))) get_class_from_element(element) else NULL
      
      fc_list[[series]][[element]] <- mat_build(
        periods,
        build_WF_ledger(
          element        = element,
          all_classes    = series_classes,
          current_class  = current_class,
          resAcctClasses = res_classes
        )
      )
    }
  }
  
  # --- E. The 'Prin_ledgers' Branch (Detailed ledgers for each Series/Class) ---
  prin_list <- list()
  for (series in series_names) {
    classes <- if (series %in% names(waterfallPrinSeries)) {
      unique(waterfallPrinSeries[[series]]$Class)
    } else character(0)
    
    if (length(classes) > 0) {
      prin_list[[series]] <- setNames(
        lapply(c(classes, "Total"), function(x) mat_build(periods, prin_cols)), 
        c(classes, "Total")
      )
    }
  }
  prin_list$Total_Series <- mat_build(periods, prin_cols)
  prin_list$Transferor   <- mat_build(periods, prin_cols)
  
  # --- F. The series 'Excess spread trigger' Branch ---
  xs_list <- list()
  for (series in series_names) {
    xs_list[[series]] <- mat_build(periods, xs_cols)
  }
  
  # --- G. Assemble the Final Shell ---
  wfShell <- list(
    Params   = opt,
    Metadata = list(
      series_table        = seriesTbl_1_DF,
      prin_logic          = waterfallPrinSeries,
      fc_logic            = waterfallFCSeries
    ),
    Alloc                 = alloc_list,
    Period                = setNames(lapply(series_names, function(x) mat_build(periods, period_cols)), series_names),
    Intraseries_float_pct = intraseries_float_pct_list,
    Waterfall             = setNames(lapply(series_names, function(x) mat_build(periods, expand_WF_names(waterfallFCSeries, x))), series_names),
    FC_ledgers            = fc_list,
    Prin_ledgers          = prin_list,
    XS                    = xs_list
  )
  
  return(wfShell)
}

# ==============================================================================
# SECTION 4 - DATA EXPORT UTILITIES (For Inspection)
# ==============================================================================

flatten_waterfall <- function(x, prefix = "", periods = NULL) {
  if (is.list(x) && !is.data.frame(x)) {
    if (is.null(names(x))) return(NULL)
    
    results <- list()
    for (nm in names(x)) {
      new_prefix <- if (nzchar(prefix)) paste0(prefix, ".", nm) else nm
      child <- flatten_waterfall(x[[nm]], new_prefix, periods)
      if (!is.null(child)) results[[length(results) + 1]] <- child
    }
    
    if (length(results) == 0) return(NULL)
    
    rows <- unique(vapply(results, nrow, integer(1)))
    if (length(rows) != 1) {
      warning("Inconsistent row counts in branch '", prefix, "'. Skipping.")
      return(NULL)
    }
    
    return(do.call(cbind, results))
  }
  
  if (is.matrix(x) || is.data.frame(x)) {
    df <- as.data.frame(x)
    
    if (!is.null(periods) && nrow(df) != periods) {
      warning("Row count mismatch for '", prefix, "'. Skipping.")
      return(NULL)
    }
    
    colnames(df) <- paste0(prefix, ".", colnames(df))
    return(df)
  }
  
  NULL
}

# ==============================================================================
# SECTION 5 - STANDALONE TESTING AREA
# ==============================================================================
# This logic only runs if 'amortCardsLiab' exists in the environment.
# Perfect for verifying that the shell builds correctly after changes.
# ==============================================================================

if (exists("amortCardsLiab")) {
  message("Testing WF_shell building...")
  
  wfShell <- wf_shell_build(
    amortCardsLiab      = amortCardsLiab,
    seriesTbl_1_DF      = seriesTbl_1_DF,
    waterfallPrinSeries = waterfallPrinSeries,
    waterfallFCSeries   = waterfallFCSeries,
    liabType            = "Revolving_01",
    resAcct             = if(exists("resAcct")) resAcct else NULL,
    trustSvcFee         = if(exists("trustSvcFee")) trustSvcFee else 0.5,
    seriesSvcFee        = if(exists("seriesSvcFee")) seriesSvcFee else 2.0,
    periods             = 5
  )
  
  # Optional: Export to CSV (Uncomment the write.csv lines to use)
  # wide_df <- flatten_waterfall(
  #   wfShell[c("Alloc", "Period", "Waterfall", "FC_ledgers", "Prin_ledgers")],
  #   periods = 5
  # )
  # if (!is.null(wide_df)) {
  #   home <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE") else path.expand("~")
  #   out_file <- file.path(home, "Downloads", paste0("waterfall_shell_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"))
  #   write.csv(wide_df, out_file, row.names = FALSE)
  #   message("Shell exported to: ", out_file)
  # }
}

# Final Timer Output
elapsed <- proc.time() - start_time
message(sprintf("WF_shell.R configured and loaded in %.3f seconds.", elapsed["elapsed"]))