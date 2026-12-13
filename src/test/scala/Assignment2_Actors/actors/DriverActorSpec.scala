package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.*
import akka.actor.testkit.typed.scaladsl.ActorTestKit

/**
  * Covers FR5: replies to an offer with acceptance or rejection, and remains able to accept a later offer
  * after rejecting an earlier one.
  *
  * Note: his does not test the Dispatcher's retry order or prevent a rejected driver from receiving the
  * same request again.
  */
object DriverActorSpec:
    def main(args: Array[String]): Unit =
        val testKit = ActorTestKit()
        try
            acceptedOfferRepliesWithAcceptedRide(testKit)
            busyDriverCanAcceptAnotherRideAfterCompletion(testKit)
            rejectedDriverCanAcceptAnotherRide(testKit)
            println("DriverActorSpec: 3 tests passed")
        finally
            testKit.shutdownTestKit()

    private def acceptedOfferRepliesWithAcceptedRide(testKit: ActorTestKit): Unit =
        val driver = Driver(DriverId(1), DriverAvailability.Available, Location(0.0, 0.0))
        val ride = createRide(RideId(1), Passenger(1))
        val driverActor = testKit.spawn(DriverActor(driver, _ => true))
        val dispatcher = testKit.createTestProbe[DispatcherActor.DispatcherCommand]()
        val acceptedRide = ride.copy(driver = Some(driver.copy(availability = DriverAvailability.OnRide)))

        driverActor ! DriverActor.OfferRequest(ride, dispatcher.ref)

        dispatcher.expectMessage(DispatcherActor.DriverAccepted(acceptedRide))

    // A busy driver ignores another offer, then accepts it after the completion message.
    private def busyDriverCanAcceptAnotherRideAfterCompletion(testKit: ActorTestKit): Unit =
        val driver = Driver(DriverId(3), DriverAvailability.Available, Location(0.0, 0.0))
        val firstRide = createRide(RideId(3), Passenger(3))
        val secondRide = createRide(RideId(4), Passenger(4))
        val driverActor = testKit.spawn(DriverActor(driver, _ => true))
        val dispatcher = testKit.createTestProbe[DispatcherActor.DispatcherCommand]()

        val firstAcceptedRide = firstRide.copy(
            driver = Some(driver.copy(availability = DriverAvailability.OnRide))
        )
        val secondAcceptedRide = secondRide.copy(
            driver = Some(driver.copy(availability = DriverAvailability.OnRide))
        )

        driverActor ! DriverActor.OfferRequest(firstRide, dispatcher.ref)
        dispatcher.expectMessage(DispatcherActor.DriverAccepted(firstAcceptedRide))

        driverActor ! DriverActor.OfferRequest(secondRide, dispatcher.ref)
        dispatcher.expectNoMessage()

        driverActor ! DriverActor.RideCompleted()
        driverActor ! DriverActor.OfferRequest(secondRide, dispatcher.ref)
        dispatcher.expectMessage(DispatcherActor.DriverAccepted(secondAcceptedRide))

    private def rejectedDriverCanAcceptAnotherRide(testKit: ActorTestKit): Unit =
        val driver = Driver(DriverId(2), DriverAvailability.Available, Location(0.0, 0.0))
        val firstRide = createRide(RideId(2), Passenger(2))
        val secondRide = createRide(RideId(3), Passenger(3))
        val driverActor = testKit.spawn(DriverActor(driver, ride => ride.id != firstRide.id))
        val dispatcher = testKit.createTestProbe[DispatcherActor.DispatcherCommand]()
        val rejectedRide = firstRide.copy(
            driver = Some(driver.copy(availability = DriverAvailability.Available))
        )
        val acceptedRide = secondRide.copy(driver = Some(driver.copy(availability = DriverAvailability.OnRide)))

        driverActor ! DriverActor.OfferRequest(firstRide, dispatcher.ref)
        dispatcher.expectMessage(DispatcherActor.DriverRejected(rejectedRide))

        driverActor ! DriverActor.OfferRequest(secondRide, dispatcher.ref)
        dispatcher.expectMessage(DispatcherActor.DriverAccepted(acceptedRide))

    private def createRide(rideId: RideId, passenger: Passenger): Ride =
        Ride(
            id = rideId,
            passenger = passenger,
            pickup = Location(1.0, 2.0),
            dropoff = Location(3.0, 4.0)
        )
