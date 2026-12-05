# Identify all attendance targets
Target_Columns <- c(
  "NumberOfAttendancesEpisode",
  names(Referral_AE_Final)[
    grepl("_Attendances$", names(Referral_AE_Final))
  ]
)