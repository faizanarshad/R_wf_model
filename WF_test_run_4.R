# ==============================================================================
# FILE: Run_waterfall_test.R
# PURPOSE: High-level wrapper and test environment for the Waterfall Engine.
# ==============================================================================

# 1. DEPENDENCIES
source("./WF_test_objects_4.R")
source("./WF_shell_4.R")
source("./WF_calcs_4.R")


# ==============================================================================
# FUNCTION DEFINITION: run_waterfall
# ==============================================================================

#' Run Complete Waterfall Model
#'
#' This wrapper acts as the main gateway to the waterfall engine. It constructs
#' the empty data shell, intercepts it to apply manual testing overrides, 
#' and then runs the math engine.
#'
#' @param amortCardsLiab Required. Asset pool data frame.
#' @param seriesTbl_1_DF Required. Series metadata data frame.
#' @param waterfallPrinSeries Required. Principal waterfall structure list.
#' @param waterfallFCSeries Required. Finance charge waterfall structure list.
#' @param liabType Optional. Defaults to "Revolving_01". Dictates behavior of the engine.
#' @param ... Optional parameters passed down to the shell builder & math engine.
#'
#' @section Standard Model Parameters (...):
#' \itemize{
#'   \item \code{trustSvcFee}: Numeric. Annual trust servicing fee rate (percent).
#'   \item \code{seriesSvcFee}: Numeric. Annual series servicing fee rate (percent).
#'   \item \code{minTransPct}: Numeric. Minimum transferor percentage (percent).
#'   \item \code{resAcct}: List. Reserve account structures.
#'   \item \code{periods}: Numeric. Caps output size (e.g., periods = 5).
#' }
#'
#' @section Developer Testing Overrides (...):
#' \itemize{
#'   \item \code{test_float_pcts}: List of vectors overriding Floating_alloc columns.
#'   \item \code{test_prin_pcts}: List of vectors overriding Prin_alloc columns.
#'   \item \code{test_fc_zero_count}: Integer. Zeroes out first N months of collections.
#' }
run_waterfall <- function(
    amortCardsLiab, 
    seriesTbl_1_DF, 
    waterfallPrinSeries, 
    waterfallFCSeries,
    liabType = "Revolving_01",
    ... 
) {
  
  # --------------------------------------------------------------------------
  # STEP 1: BUILD THE DATA STRUCTURE (The "Shell")
  # --------------------------------------------------------------------------
  # wf_shell_build creates empty matrices based on your asset data and 
  # metadata instructions. It stores all inputs in a single "suitcase" (wfShell).
  wfShell <- wf_shell_build(
    amortCardsLiab      = amortCardsLiab, 
    seriesTbl_1_DF      = seriesTbl_1_DF, 
    waterfallPrinSeries = waterfallPrinSeries, 
    waterfallFCSeries   = waterfallFCSeries,
    liabType            = liabType,
    ...
  )
  
  params <- wfShell$Params
  
  # --------------------------------------------------------------------------
  # STEP 2: APPLY TEST OVERRIDES (The "Hooks")
  # --------------------------------------------------------------------------
  # These hooks intercept the empty shell BEFORE it hits the math engine. This
  # lets us bypass standard auto-calculations to test specific edge-cases.
  
  # --- Hook A: Override Floating Allocation Percentages ---
  if (!is.null(params$test_float_pcts)) {
    mock_data <- params$test_float_pcts
    for (s_name in names(mock_data)) {
      if (s_name %in% names(wfShell$Alloc$Pct)) {
        mock_vec <- mock_data[[s_name]]
        n_rows   <- nrow(wfShell$Alloc$Pct[[s_name]])
        
        if (length(mock_vec) == n_rows) {
          wfShell$Alloc$Pct[[s_name]][, "Floating_alloc"] <- mock_vec
        }
      }
    }
  }
  
  # --- Hook B: Zero-out Finance Charge Collections ---
  # Simulates cash droughts by zeroing out the first N periods.
  if (!is.null(params$test_fc_zero_count)) {
    n_zero <- params$test_fc_zero_count
    max_p  <- nrow(wfShell$Alloc$Asset_pool)
    
    if (n_zero > 0 && n_zero <= max_p) {
      wfShell$Alloc$Asset_pool[1:n_zero, "FC_collections"] <- 0
    }
  }
  
  # --- Hook C: Override Principal Allocation Percentages ---
  if (!is.null(params$test_prin_pcts)) {
    mock_data_prin <- params$test_prin_pcts
    for (s_name in names(mock_data_prin)) {
      if (s_name %in% names(wfShell$Alloc$Pct)) {
        if (length(mock_data_prin[[s_name]]) == nrow(wfShell$Alloc$Pct[[s_name]])) {
          wfShell$Alloc$Pct[[s_name]][, "Prin_alloc"] <- mock_data_prin[[s_name]]
        }
      }
    }
  }
  
  # --- Hook D: Override Prin_ledgers End_investor_int/ End_nominal_bal / Principal_advance ---
  if (!is.null(params$test_end_investor_int)) {
    mock_eii <- params$test_end_investor_int
    
    for (s_name in names(mock_eii)) {
      if (s_name %in% names(wfShell$Prin_ledgers)) {
        for (bucket_name in names(mock_eii[[s_name]])) {
          if (bucket_name %in% names(wfShell$Prin_ledgers[[s_name]])) {
            mock_vec <- mock_eii[[s_name]][[bucket_name]]
            n_rows   <- nrow(wfShell$Prin_ledgers[[s_name]][[bucket_name]])
            
            if (length(mock_vec) == 1) {
              mock_vec <- rep(mock_vec, n_rows)
            }
            
            if (length(mock_vec) == n_rows) {
              wfShell$Prin_ledgers[[s_name]][[bucket_name]][, "End_investor_int"] <- mock_vec
            }
          }
        }
      }
    }
  }
  
  if (!is.null(params$test_principal_advance)) {
    mock_pa <- params$test_principal_advance
    
    for (s_name in names(mock_pa)) {
      if (s_name %in% names(wfShell$Prin_ledgers)) {
        for (bucket_name in names(mock_pa[[s_name]])) {
          if (bucket_name %in% names(wfShell$Prin_ledgers[[s_name]])) {
            mock_vec <- mock_pa[[s_name]][[bucket_name]]
            n_rows   <- nrow(wfShell$Prin_ledgers[[s_name]][[bucket_name]])
            
            if (length(mock_vec) == 1) {
              mock_vec <- rep(mock_vec, n_rows)
            }
            
            if (length(mock_vec) == n_rows) {
              wfShell$Prin_ledgers[[s_name]][[bucket_name]][, "Principal_advance"] <- mock_vec
            }
          }
        }
      }
    }
  }
  
  # --- Hook E: Override Prin_ledgers End_nominal_bal ---
  if (!is.null(params$test_end_nominal_bal)) {
    mock_enb <- params$test_end_nominal_bal
    
    for (s_name in names(mock_enb)) {
      if (s_name %in% names(wfShell$Prin_ledgers)) {
        for (bucket_name in names(mock_enb[[s_name]])) {
          if (bucket_name %in% names(wfShell$Prin_ledgers[[s_name]])) {
            mock_vec <- mock_enb[[s_name]][[bucket_name]]
            n_rows   <- nrow(wfShell$Prin_ledgers[[s_name]][[bucket_name]])
            
            if (length(mock_vec) == 1) {
              mock_vec <- rep(mock_vec, n_rows)
            }
            
            if (length(mock_vec) == n_rows) {
              wfShell$Prin_ledgers[[s_name]][[bucket_name]][, "End_nominal_bal"] <- mock_vec
            }
          }
        }
      }
    }
  }
  
  # --- Hook F: Override XS average rates ---
  if (!is.null(params$test_xs_rate_avg)) {
    mock_xs <- params$test_xs_rate_avg
    
    for (s_name in names(mock_xs)) {
      if (s_name %in% names(wfShell$XS)) {
        mock_vec <- mock_xs[[s_name]]
        n_rows   <- nrow(wfShell$XS[[s_name]])
        
        if (length(mock_vec) == n_rows) {
          wfShell$XS[[s_name]][, "xs_rate_avg"] <- mock_vec
        }
      }
    }
  }
  
  # --------------------------------------------------------------------------
  # STEP 3: EXECUTE CALCULATIONS
  # --------------------------------------------------------------------------
  # Passes the intercepted shell to the math engine. The engine loops through
  # period-by-period and populates the matrices.
  wfFinal <- wf_calcs(wfShell = wfShell)
  
  return(wfFinal)
}


# ==============================================================================
# EXECUTION ENVIRONMENT (Sandbox for Testing)
# ==============================================================================

# --- A. DEFINE MOCK INPUTS (To replicate Excel outputs) ---
mock_float_allocations <- list(
  Series_One = c(0.25, 0.2204433, 0.1918331, 0.1641452, 0.1373562),
  Series_Two = c(0.00, 0.0000000, 0.4853309, 0.4279519, 0.3724101)
)

mock_prin_allocations <- list(
  Series_One = c(0.25000, 0.246305, 0.242665, 0.239079, 0.235546),
  Series_Two = c(0.00000, 0.000000, 0.485331, 0.478158, 0.471092)
)

mock_end_investor_int <- list(
  Series_One = list(
    Class_A = c(17600,15000,12500, 10000,7416),
    Class_B = c(4875,4763,4664,4578,4590),
    Class_C = 0,
    Total   = c(22375,19763,17164,14578,12006)
  ),
  Series_Two = list(
    Class_A = c(0,0,44750,39526,34329),
    Class_B = c(rep(0, times =5)),
    Class_C = c(rep(0, times =5)),
    Class_D = c(rep(0, times =5)),
    Class_E = c(rep(0, times =5)),
    Class_F = c(rep(0, times =5)),
    Class_G = c(rep(0, times =5)),
    Total   = c(0,0,44750,39526,34329)
  )
)

mock_principal_advance <- list(
  Series_One = list(
    Class_A = c(20000,0,0,0,0),
    Class_B = c(5000,0,0,0,0),
    Class_C = 0,
    Total   = c(25000,0,0,0,0)
  ),
  Series_Two = list(
    Class_A = c(0,0,50000,0,0),
    Class_B = c(rep(0, times =5)),
    Class_C = c(rep(0, times =5)),
    Class_D = c(rep(0, times =5)),
    Class_E = c(rep(0, times =5)),
    Class_F = c(rep(0, times =5)),
    Class_G = c(rep(0, times =5)),
    Total   = c(0,0,50000,0,0)
  )
)

mock_end_nominal_bal <- list(
  Series_One = list(
    Class_A = c(17600, 15000, 12500, 10000, 7416),
    Class_B = c(5000, 5000, 5000, 5000, 5000)
  ),
  Series_Two = list(
    Class_A = c(0, 0, 45000, 39761, 34342)
  )
)


mock_xs_rate_avg <- list(
  Series_One = c(4, 1, 0, 0, 0),
  Series_Two = c(0, 0, 1, 2, 0)
)


# --- B. RUN THE WATERFALL ---
# Toggle testing overrides on/off by commenting out the `test_` parameters.
wfFinal <- run_waterfall(
  amortCardsLiab         = amortCardsLiab,
  seriesTbl_1_DF         = seriesTbl_1_DF,
  waterfallPrinSeries    = waterfallPrinSeries,
  waterfallFCSeries      = waterfallFCSeries,
  liabType               = "Revolving_01",
  
  # Financial Setup
  trustSvcFee            = 0.25,
  seriesSvcFee           = 2.00,
  minTransPct            = 5.0,
  
  # Testing Overrides (Turn these off for standard production runs)
  test_float_pcts        = mock_float_allocations, 
  test_prin_pcts         = mock_prin_allocations,  
  test_end_investor_int  = mock_end_investor_int,
  test_end_nominal_bal   = mock_end_nominal_bal,
  test_principal_advance = mock_principal_advance,
  test_legal_final       = c(Series_One = 12), 
  test_xs_rate_avg       = mock_xs_rate_avg,
  test_fc_zero_count     = 3, # Inject 0's into first 3 periods to test calculations
  periods                = 5  # Show only 5 periods for brevity 
)


# --- C. VIEW RESULTS ---
# View the list of filled matrices
# print(wfFinal$Alloc[1:9])
# names(wfFinal$Alloc)

# Optional: Export to CSV (Uncomment the write.csv lines to use)
wide_df <- flatten_waterfall(
  wfFinal[c("Alloc", "Period", "Intraseries_float_pct", "Waterfall", "FC_ledgers", "Prin_ledgers","XS")],
  periods = 5
)
if (!is.null(wide_df)) {
  home <- if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE") else path.expand("~")
  out_file <- file.path(home, "Downloads", paste0("waterfall_final_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"))
  write.csv(wide_df, out_file, row.names = FALSE)
  message("WF exported to: ", out_file)
}
