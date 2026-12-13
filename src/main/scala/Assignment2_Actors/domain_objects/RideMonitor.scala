package Assignment2_Actors.domain_objects

final case class CompletedRide(
    ride: Ride, 
    cost: Double, 
    paid: Boolean
)

final case class RideMonitor(
    completedRides: Set[CompletedRide]
): 

    def countTotal(): Int = 
        completedRides.knownSize

    def countTotalSales(): Double = 
        completedRides.filter(_.paid).foldLeft(0.0)((total, ride) => total + ride.cost)

    def addRide(ride: Ride, cost: Double, paid: Boolean): Either[String, RideMonitor] = 
        val completedRide = CompletedRide(ride, cost, paid)
        if completedRides.contains(completedRide) then 
            Left(s"This ride was already completed, cannot add again")
        else 
            Right(copy(completedRides = completedRides.+(CompletedRide(ride, cost, paid))))