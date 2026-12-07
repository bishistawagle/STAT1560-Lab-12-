# STAT1560-Lab-12-
(Bishista W. and Daniel S.)

This is our submission for Week 12/13 lab. There are three .R scripts as part of the submissions. The first is bikes_function.R which is partially the same as last week's submission. However, it also includes four new functions. The first new function is even_placement which allows the user to get the placement recommendation for the bikes in the different station when diving evenly. The next function is placement which allows the user to do the same but by taking into account the demand so that more bikes go to the station with more demand. The next function is evaluate_placement which looks at how the placements fare in a simulated world with simulated customer arrival times. This gives us the percentage of requests served. This allows us to compare two different placement recommendations such as the even one and the demand adjusted one. 

These functions are called in Analysis.R where we estimate the demand/rates based on the sample_bikes.csv data. Then, we look at the placement for a fleet size of 100. Then, we evaluate that vs an even placement and compare their results. We simulate this for 100 days and look at the results accordingly. If the percentage of requests served is greater in the demand adjusted placement, we recommend it. In our code, we also return a data frame (which is our result) that shows how much better the demand adjusted placement does in comparison to the even placement.

Finally, we test the code for two conditions as mentioned in the question quarto document. We check for the case when the origin station has no bikes and also check the case when the trip is to and from the same station. As you can see, the tests all pass.

Hope you find our code useful!
