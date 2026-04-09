##########################################################################################
### Below are temporary placeholder static lists used for testing purposes             ###
### To be eventually replaced by dynamic, reactive lists transmitted from other module ###
##########################################################################################

trustSvcFee <- 0.25

seriesSvcFee <- 2

# To consider series by series servicing fee later
# seriesSvcFee <- list(
#   Series_One = 2.0,
#   Series_Two = 2.5,
#   Series_Three = 3
# )

seriesTbl_1_DF <- data.frame(
  "Series One" = c(1, 24, 3, 0, 0, 0, 25000, "Click cell"),
  "Series Two" = c(3, 24, 3, 0, 0, 0, 50000, "Click cell"),
  row.names = c(
    "Issuance period",
    "Scheduled amort period",
    "Nbr of months avg XS",
    "Average XS trigger",
    "Series transferor %",
    "Available pool balance",
    "Target issuance amount",
    "Select series waterfall"
  ),
  check.names = FALSE,
  stringsAsFactors = FALSE
)

# Below reflecting waterfall structure used in the XLS:
waterfallFCSeries <- list(
  Series_One = c(
    'Series_Servicing_Fee',
    'Class_A_interest',
    'Class_B_interest',
    'Reserve_account',
    'Class_A_asset_chargeoffs',
    'Class_A_note_chargeoffs', # Note_chargeoffs interchangeable with investor_CO
    'Class_B_asset_chargeoffs',
    'Class_B_note_chargeoffs',
    'Class_C_interest',
    'Class_C_asset_chargeoffs',
    'Class_C_note_chargeoffs'
  ),
  Series_Two = c(
    'Series_Servicing_Fee',
    'Class_A_interest',
    'Class_B_interest',
    'Class_C_interest',
    'Class_D_interest',
    'Reserve_account',
    'Class_A_asset_chargeoffs',
    'Class_A_note_chargeoffs',
    'Class_B_asset_chargeoffs',
    'Class_B_note_chargeoffs',
    'Class_C_asset_chargeoffs',
    'Class_C_note_chargeoffs',
    'Class_D_asset_chargeoffs',
    'Class_D_note_chargeoffs',
    'Class_E_interest',
    'Class_E_asset_chargeoffs',
    'Class_E_note_chargeoffs',
    'Class_F_interest',
    'Class_F_asset_chargeoffs',
    'Class_F_note_chargeoffs',
    'Class_G_interest',
    'Class_G_asset_chargeoffs',
    'Class_G_note_chargeoffs'
  ),
  Series_Three = c(
    'Class_A_interest',
    'Reserve_account',
    'Class_A_asset_chargeoffs',
    'Class_A_note_chargeoffs',
    'Class_B_interest',
    'Class_B_asset_chargeoffs',
    'Class_B_note_chargeoffs'
  )
)

# Test
# waterfallFCSeries <- list(
#   Series_One = c(
#     'Class_A_interest',
#     'Class_B_interest'
#   ),
#   Series_Two = c(
#     "Class_A_interest",
#     "Reserve_account",
#     "Class_A_asset_chargeoffs"
#   )
# )


# Test
# waterfallFCSeries <- list(
#   Series_One = c(
#     'Class_A-1_interest',
#     'Class_A-2_interest',
#     'Class_A-3_interest',#     
#     'Class_B_interest'
#   ),
#   Series_Two = c(
#     'Reserve_account',
#     'Class_A-1_interest',
#     'Class_A-2_interest',
#     'Class_A-3_interest',
#     'Class_B_interest',
#     'Class_C_interest',
#     'Series_Servicing_Fee'
#   )
# )



resAcct <- list(
  Series_One = list(
    resDeposit = 500,
    Target = 0.02,
    Floor = 0.005,
    # Classes = c('A','B','C')
    Classes = c('A','B')
  ),
  Series_Two = list(
    resDeposit = 500,
    Target = 0.02,
    Floor = 0.005,
    Classes = c('A')
  ),
  Series_Three = list(
    resDeposit = 500,
    Target = 0.02,
    Floor = 0.005,
    Classes = c('A')
  )
)

# Interest rates assumptions for waterfall testing and build
rates <- list(
  Series_One = list(
    Class_A = 0.04,
    Class_B = 0.06
  ),
  Series_Two = list(
    Class_A =0.05)
)

# Test
# waterfallPrinSeries <- list(
#   Series_One = data.frame(
#     # Class = c('Class_A','Class_B','Class_C','Class_D','Class_E','Class_F','Class_G'),
#     # ClassPct = c(0.5,0.2,0.06,0.06,0.06,0.06,0.06)
#     Class = c('Class_A','Class_B'),
#     ClassPct = c(0.8,0.2)
#   ),
#   Series_Two = data.frame(
#     Class = c('Class_A'),
#     ClassPct = c(1)
#   ),
#   Series_Three = data.frame(
#     Class = c('Class_A','Class_B'),
#     ClassPct = c(0.5,0.5)
#   )
# )

# Reflecting static structure of XLS:
waterfallPrinSeries <- list(
  Series_One = data.frame(
    Class = c('Class_A','Class_B', 'Class_C'),
    ClassPct = c(0.8,0.2, 0)
  ),
  Series_Two = data.frame(
    Class = c('Class_A','Class_B','Class_C', 'Class_D','Class_E', 'Class_F','Class_G'),
    ClassPct = c(1, 0, 0, 0, 0, 0, 0)
  ),
  Series_Three = data.frame(
    Class = c('Class_A','Class_B'),
    ClassPct = c(0.5,0.5)
  )
)


# Replace later with dynamic module-fed objects, to expand seriesTbl_1_DF to include
legal_final <- c(
  Series_One = 12,
  Series_Two = 24,
  Series_Three = 24
)

terminal_mo <- 60