# Le journal d'erreurs est défini dans utils.R. Les tests qui chargent un
# moteur instrumenté doivent pouvoir appeler `nutri_log_error()` même lorsqu'ils
# ne sourcent pas utils.R explicitement.
if (!exists("nutri_log_error", mode = "function")) {
  source("../../utils.R", chdir = TRUE)
}
