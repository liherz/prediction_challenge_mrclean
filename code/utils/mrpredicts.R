# ------------------------------------------------------------------------------
# code/utils/mrpredicts.R   (NEW FILE - moved out of 04_results_mrpred_dl_model.R)
# Identical formula to your calculate_mrpred(), with two additions:
#   - argument `intercepts` ("hermes" = your current choice, or "registry")
#   - argument `evt_override` (NULL = actual treatment; 1/0 = force EVT yes/no,
#     needed to recompute the treatment benefit shown by the web tool)
# In 04_results_mrpred_dl_model.R replace the function definition by:
#   source("code/utils/mrpredicts.R")
# ------------------------------------------------------------------------------

calculate_mrpred <- function(dat, id, aspect_col, loc_col, collat_col, glucose_col, groin_col,
                             intercepts = c("hermes", "registry"), evt_override = NULL) {
  intercepts <- match.arg(intercepts)
  id <- dat[[id]]

  EVT <- if (is.null(evt_override)) ifelse(dat$iat == "yes", 1, 0) else rep(evt_override, nrow(dat))
  age <- as.numeric(dat$age)
  NIHSS <- as.numeric(dat$nihss_bl)
  premrs <- as.numeric(as.character(dat$premrs))
  diabetes <- ifelse(dat$mh_diabetes == "yes", 1, 0)
  BP <- as.numeric(dat$sbp_bl)
  IVT <- ifelse(dat$ivt == "yes", 1, 0)
  glucose <- as.numeric(dat[[glucose_col]] * 18.02)   # mmol/l -> mg/dl
  ASPECTS <- as.numeric(dat[[aspect_col]])
  location <- as.character(dat[[loc_col]])
  collaterals <- as.numeric(as.character(dat[[collat_col]]))
  onsettogroin <- as.numeric(dat[[groin_col]])

  intercept <- switch(intercepts,
    hermes   = c(-1.35209, -0.0966187, 0.854397, 1.68040, 2.86330, 3.52439),
    registry = c(-1.95789, -0.423007, 0.704584, 1.47090, 2.16359, 2.52240))

  lp <- 0.401368*EVT - 0.0118443*age - 1.92454e-05*pmax(age-46,0)^3 +
    4.98209e-05*pmax(age-67.5,0)^3 - 3.05755e-05*pmax(age-81,0)^3 -
    0.0737296*NIHSS - 0.427549*premrs - 0.458441*diabetes +
    0.00124704*BP - 3.38789e-06*pmax(BP-115,0)^3 +
    6.45817e-06*pmax(BP-144,0)^3 - 3.07028e-06*pmax(BP-176,0)^3 +
    0.0947369*IVT - 0.00469116*glucose + 4.51697e-07*pmax(glucose-94.5,0)^3 -
    7.22715e-07*pmax(glucose-121.8,0)^3 + 2.71018e-07*pmax(glucose-167.3,0)^3 +
    0.122167*ASPECTS + 0.501521*(location == "M1") + 0.883908*(location == "M2") +
    0.258226*collaterals + 0.230021*EVT*collaterals -
    0.00213380*onsettogroin - 0.00116301*EVT*onsettogroin

  cdf_mrs <- cbind(0, sapply(intercept, function(a) plogis(lp + a)), 1)
  pdf_mrs <- t(apply(cdf_mrs, 1, diff))
  colnames(pdf_mrs) <- paste0("mrpred_prob", 0:6)
  pred_mrs <- apply(pdf_mrs, 1, which.max) - 1

  data.frame(id = id, pdf_mrs,
             mrpred_pred = pred_mrs,
             mrpred_pred_bin = ifelse(pred_mrs <= 2, 1, 0),
             mrpred_prob_fav = rowSums(pdf_mrs[, 1:3]),
             mrpred_prob_unfav = rowSums(pdf_mrs[, 4:7]))
}
