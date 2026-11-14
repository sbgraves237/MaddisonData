test_that("summary.MaddisonLeaders", {
  GBR_USA <- subset(MaddisonData, ISO %in% c('GBR', 'USA'))
  GB_US <- summary(GBR_USA) 
  expect_identical(class(GB_US), 'data.frame')
  expect_identical(dim(GB_US), c(2L, 11L))
  expect_identical(names(GB_US), 
      c('ISO', 'yrBeginGDPpc', 'yrEndGDPpc', 'p_naGDPpc', 
              'yrBeginPop', 'yrEndPop', 'p_naPop',
              'yrBeginGDP', 'yrEndGDP', 'p_naGDP', "p_contiguous") )
  dyGDPpc <- with(GB_US, yrEndGDPpc - yrBeginGDPpc)
  expect_gte(min(dyGDPpc), 0)
#
  dyPop <- with(GB_US, yrEndGDPpc - yrBeginGDPpc)
  expect_gte(min(dyPop), 0)
#
  dyGDP <- with(GB_US, yrEndGDP - yrBeginGDP)
  expect_gte(min(dyGDP), 0)
#
  expect_all_true(with(GB_US, p_naGDP>=pmax(p_naGDPpc, p_naPop)))
  expect_all_true(with(GB_US, p_contiguous<=(1-p_naGDP)))
})
