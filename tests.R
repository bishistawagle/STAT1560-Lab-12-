source("bikes_functions.R")

# This test ensures that the percent served is as expected (2/3 or 66.66667%) and
# inventory is never negative and that the sum of served and unserved requests
# adds up to the total and that the total number of bikes after the placement 
# is equal to the total number of bikes before for a case with empty origin.
# Here, station 1 has no bikes. Therefore, only 2 out of the 3 trips could take
# place giving a 2/3 percent served. All the tests pass.

empty_origin_placement_test <- data.frame(station = c("1", "2"),
                                    bikes_allocation = c(0, 2))
arrival_test_1 <- data.frame(origin = c("1", "2", "2"), 
                             destination = c("2", "1", "1"),
                             arrival_time = c("2026-12-06 09:00:00",
                                              "2026-12-06 09:10:00",
                                              "2026-12-06 09:15:00"))
  
test_result_1 <- evaluate_placement(empty_origin_placement_test, 
                                  arrival_test_1)
expect_equal(test_result_1$eval_results$percent_served, 66.666667)
expect_equal(sum(test_result_1$eval_results$served, 
                 test_result_1$eval_results$unserved), 3)
expect_true(all(test_result_1$final_placement$bikes_allocation >= 0))
expect_equal(sum(test_result_1$final_placement$bikes_allocation), 2)

# This test ensures that the percent served is as expected (100%)) and
# inventory is never negative and that the sum of served and unserved requests
# adds up to the total and that the total number of bikes after the placement 
# is equal to the total number of bikes before for a case with start station and
# end station same. Here, a trip starts from 1 and ends at 1. Since there are 2
# bikes at 1 to begin with, both the trips (to 1 and to 2) take place giving a 
# 100% served percentage. All the tests pass.

same_station_placement_test <- data.frame(station = c("1", "2"),
                                          bikes_allocation = c(2, 1))
arrival_test_2 <- data.frame(origin = c("1", "1"),
                             destination = c("1", "2"),
                             arrival_time = c("2026-12-06 09:00:00",
                                              "2026-12-06 09:10:00"))
test_result_2 <- evaluate_placement(same_station_placement_test, arrival_test_2)
expect_equal(test_result_2$eval_results$percent_served, 100)
expect_equal(sum(test_result_2$eval_results$served,
                 test_result_2$eval_results$unserved), 2)
expect_true(all(test_result_2$final_placement$bikes_allocation >= 0))
expect_equal(sum(test_result_2$final_placement$bikes_allocation), 3)
