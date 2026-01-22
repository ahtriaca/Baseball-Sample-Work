calculate_catcher_framing <- function(predicted_data, catcher_column = "Catcher", catcher_team_column = "CatcherTeam") {
  framing_data <- predicted_data %>%
    filter(
      PitchCall %in% c("STRIKECALLED", "BALLCALLED"),
      !!sym(catcher_team_column) == "D.C_GRA"     
    ) %>%
    mutate(
      CalledStrike = ifelse(PitchCall == "STRIKECALLED", 1, 0),
      FramingImpact = CalledStrike - StrikeProb
    ) %>%
    filter(StrikeProb >= 0.03 & StrikeProb <= 0.97) %>%
    rename(Catcher = all_of(catcher_column),
           CatcherTeam = all_of(catcher_team_column))
  
  catcher_summary <- framing_data %>%
    group_by(Catcher, CatcherTeam) %>%  # Include CatcherTeam here
    summarise(
      TotalPitches = n(),
      AvgStrikeProb = mean(StrikeProb),
      ActualStrikeRate = mean(CalledStrike),
      StrikeRateDiff = ActualStrikeRate - AvgStrikeProb,
      FramingRuns = sum(FramingImpact),
      FramingRunsPerPitch = mean(FramingImpact),
      .groups = "drop"
    ) %>%
    arrange(desc(FramingRunsPerPitch))
  
  return(catcher_summary)
}
