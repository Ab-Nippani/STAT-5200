# data/

Three analysis files, built by `data_creation/make_analysis_data.R`. They are git-ignored.

- `ac_panel.csv`: one row per constituency and election (2015, 2020, 2025). Sources: ECI statistical reports; Census 2001/2011 (CMM); SHRUG v2.1 (2011 controls, SECC–Census gap).
- `ac_cross.csv`: one row per constituency. Electors before the SIR (24 June 2025) and in the draft roll (1 August 2025) are summed from the deletion lists and draft-roll covers of all 90,712 booths.
- `village.csv`: one row per linked rural village. Deletions from the SIR lists, aggregated from booths linked to Census 2011 villages.

All counts are aggregates; no names or voter ID numbers.
