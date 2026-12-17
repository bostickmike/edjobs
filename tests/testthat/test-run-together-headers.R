test_that("run-together section headers split with or without a space before them", {
  # rvest 1.0.5's html_text2() dropped the space between two inline elements, 1.1.0 keeps it (Swan River, MT).
  old <- "(click here for substitute application)Aide Positions:Paraprofessional (Full Time)Classified Positions:Custodian (Full Time)Coaching Positions:No positions open at this time."
  new <- "(click here for substitute application) Aide Positions: Paraprofessional (Full Time) Classified Positions: Custodian (Full Time) Coaching Positions: No positions open at this time."
  want <- c("Paraprofessional (Full Time)", "Custodian (Full Time)")
  expect_equal(apptegy_title_lines(old), want)
  expect_equal(apptegy_title_lines(new), want)
})
