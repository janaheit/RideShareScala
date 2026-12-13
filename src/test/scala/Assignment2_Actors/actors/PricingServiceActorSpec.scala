package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.*
import akka.actor.testkit.typed.scaladsl.ActorTestKit

/**
  * Covers FR3: calculates a deterministic fare from pickup-to-drop-off Euclidean distance and returns
  * the same fare for repeated requests.
  */
object PricingServiceActorSpec:
    def main(args: Array[String]): Unit =
        val testKit = ActorTestKit()
        try
            fareIsBasedOnEuclideanDistanceAndIsDeterministic(testKit)
            println("PricingServiceActorSpec: 1 test passed")
        finally
            testKit.shutdownTestKit()

    private def fareIsBasedOnEuclideanDistanceAndIsDeterministic(testKit: ActorTestKit): Unit =
        val ride = Ride(
            id = RideId(1),
            passenger = Passenger(1),
            pickup = Location(0.0, 0.0),
            dropoff = Location(3.0, 4.0)
        )
        val pricingService = testKit.spawn(PricingServiceActor())
        val dispatcher = testKit.createTestProbe[DispatcherActor.DispatcherCommand]()
        val expectedReply = DispatcherActor.PricingReply(ride, 2.5)

        pricingService ! PricingServiceActor.PricingRequested(ride, dispatcher.ref)
        dispatcher.expectMessage(expectedReply)

        pricingService ! PricingServiceActor.PricingRequested(ride, dispatcher.ref)
        dispatcher.expectMessage(expectedReply)
