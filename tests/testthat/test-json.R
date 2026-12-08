test_that("JSON writes the engine's f64 fields with a decimal point, as serde does", {
  json <- to_json(list(
    name = 'a,"weight":3',
    dataset = 1,
    comparisons = list(list(weight = 10, cutoffs = list(close = 1, partial = 0.8),
      comparator = list(distance = list(exact = 50L, close = 250L, partial = 1000L)))),
    hardRules = list(list(condition = list(kind = "differsByMoreThan", amount = 2)))
  ))
  expect_equal(json, paste0('{"name":"a,\\"weight\\":3","dataset":1,',
    '"comparisons":[{"weight":10.0,"cutoffs":{"close":1.0,"partial":0.8},',
    '"comparator":{"distance":{"exact":50,"close":250,"partial":1000}}}],',
    '"hardRules":[{"condition":{"kind":"differsByMoreThan","amount":2.0}}]}'))
})
