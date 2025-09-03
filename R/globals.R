# Define sets
pe <- c("NBR", "NUC", "BIO")  # primary energy
oth <- c("AFOLU", "IND")      # other emission reductions
cc <- c("CCS_FOSS", "CCS_BIO", "CCS_IND", "CCS_DAC") # carbon capture
all_sets <- c(pe, oth, cc, "F") # Note: "F" stands for final energy, all_sets includes all abatement options, but not "FOSS"

# Silence R CMD check NOTES about NSE variables
if (getRversion() >= "2.15.1") utils::globalVariables(
  c("FOSS","segment_indices","S_CCS_POT_SLOPE","S_CCS_POT_INTERCEPT","ccs_pot",
    "id","value","CCS_BIO","CCS_DAC","CCS_IND","CCS_FOSS","Year",
    "difference","column","em_gross","em_net","cdr","cdr_updated", "parameters_ls")
)
