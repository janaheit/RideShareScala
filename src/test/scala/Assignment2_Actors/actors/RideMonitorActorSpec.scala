package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.*
import akka.actor.testkit.typed.scaladsl.BehaviorTestKit

/**
  * Covers FR10: records successful and failed completed rides, counts both, totals only successful fares,
  * and ignores a duplicate ride completion.
  */
object RideMonitorActorSpec:
    def main(args: Array[String]): Unit =
        tracksCompletedRidesAndPaidSales()
        println("RideMonitorActorSpec: 1 test passed")

    private def tracksCompletedRidesAndPaidSales(): Unit =
        val monitor = BehaviorTestKit(RideMonitorActor())
        val paidRide = createRide(RideId(1), Passenger(1))
        val unpaidRide = createRide(RideId(2), Passenger(2))

        monitor.run(RideMonitorActor.RideCompleted(paidRide, 10.0, paid = true))
        monitor.run(RideMonitorActor.RideCompleted(unpaidRide, 20.0, paid = false))

        monitor.run(RideMonitorActor.LogTotalRides())
        assert(monitor.logEntries().last.message == "The total rides that were completed are 2")

        monitor.run(RideMonitorActor.LogTotalSales())
        assert(monitor.logEntries().last.message == "The total sales made were 10.0 euros")

        // does not record double!
        monitor.run(RideMonitorActor.RideCompleted(paidRide, 10.0, paid = true))
        monitor.run(RideMonitorActor.LogTotalRides())
        assert(monitor.logEntries().last.message == "The total rides that were completed are 2")

    private def createRide(rideId: RideId, passenger: Passenger): Ride =
        Ride(
            id = rideId,
            passenger = passenger,
            pickup = Location(1.0, 2.0),
            dropoff = Location(3.0, 4.0)
        )
