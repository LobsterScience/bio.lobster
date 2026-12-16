#' @export
#' @export
eggProduction <- function(cl, lfa, year) {
  
  lfa_map <- c(
    "27N" = "LFA27-30",
    "27S" = "LFA27-30",
    "27" = "LFA27-30",
    "29" = "LFA29",
    "28" = "LFA28,30",
    "30" = "LFA28,30",
    "31A" = "LFA31A",
    "31B" = "LFA32",
    "311" = "LFA31A",
    "312" = "LFA32",
    "32" = "LFA32",
    "33E" = "LFA33",
    "33W" = "LFA33",
    "33" = "LFA33",
    "34" = "LFA34",
    "35" = "LFA35",
    "36" = "LFA36",
    "37" = "LFA38",
    "38" = "LFA38",
    "40" = "LFA41",
    "41" = "LFA41"
  )
  
  lfa <- sub("^LFA", "", as.character(lfa))
  lfa <- sub("^L", "", lfa)
   lfa2 <- unname(lfa_map[lfa])
  
  # Identify framework LFAs
  FW <- lfa2 %in% c("LFA33", "LFA40", "LFA34", "LFA41")
  
  mat_HCR <- read.csv(file.path(git.repo, "bio.lobster.data","HCR", "mat_pars.csv"))
  
  mat_FW <- read.csv(file.path(git.repo, "bio.lobster.data","HCR", "mat_pars_33_34_41_fw.csv"))
  
  # Fecundity parameters, clutch fullness adj is from Cook et al HCR paper
  fec <- data.frame(
    LFA = c("LFA27-30", "LFA33", "all areas",'clutch_full_adj'),
    a = c(0.000057, 0.003135, 0.00256,0.0106884),
    b = c(4.28, 3.354, 3.409,3.0903876)
  )
  
  jj <- match(lfa2, fec$LFA)
  jj[is.na(jj)] <- match("all areas", fec$LFA)
  
  Eggs <- fec$a[4] * cl^fec$b[4]
  
  pMat <- mapply(function(l, y, fw, length) {
    if (fw) {  mat <- mat_FW
              ii <- which(y >= mat$minYear &y <= mat$maxYear)
              } else {
              mat <- mat_HCR
              ii <- which(mat$LFA == l &y >= mat$minYear & y <= mat$maxYear )
              }
              plogis(-(mat$a[ii] + mat$b[ii] * length))
              }, lfa2, year, FW, cl)
  Pspawn <- ifelse(cl < 120, 0.5, 2/3)
  as.numeric(pMat * Eggs * Pspawn)
}