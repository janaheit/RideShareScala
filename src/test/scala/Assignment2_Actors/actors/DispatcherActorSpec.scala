package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.*
import akka.actor.testkit.typed.scaladsl.ActorTestKit
import Assignment2_Actors.actors.PassengerBlacklistActor.QueryBlacklist

/**
  * Covers requirements:
  * - FR2: rejects blacklisted passengers before offering a ride to a driver, and prevents a passenger
  *   from having more than one pending or active ride.
  */
object DispatcherActorSpec:
    def main(args: Array[String]): Unit =
        val testKit = ActorTestKit()
        try
            rejectsBlacklistedPassengerWithoutOfferingRide(testKit)
            rejectsDuplicatePendingAndActiveRideRequests(testKit)
            rejectsRideWhenNoDriversAreAvailableAndAllowsRetry(testKit)
            selectsClosestAvailableDriver(testKit)
            selectsLowerIdDriverForEqualDistance(testKit)
            offersRideToSecondClosestAfterFirstRejects(testKit)
            rejectsRideWhenAllOfferedDriversReject(testKit)
            keepsRejectedDriverAvailableForAnotherRide(testKit)
            doesNotAssignActiveDriverToAnotherPassenger(testKit)
            assignsOneDriverToOnlyOneOfTwoConcurrentRequests(testKit)
            completesAcceptedRideAndProcessesPayment(testKit)
            allowsAnotherRideAfterPaymentFailure(testKit)
            println("DispatcherActorSpec: 12 tests passed")
        finally
            testKit.shutdownTestKit()

    // Rejects a blacklisted passenger and verifies no driver receives an offer.
    private def rejectsBlacklistedPassengerWithoutOfferingRide(testKit: ActorTestKit): Unit =
        val driver = Driver(DriverId(1), DriverAvailability.Available, Location(0.0, 0.0))
        val driverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val passengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val blacklistActor = testKit.createTestProbe[PassengerBlacklistActor.BlacklistCommand]()
        val bankActor = testKit.createTestProbe[BankActor.BankCommand]()
        val pricingServiceActor = testKit.createTestProbe[PricingServiceActor.PricingCommand]()
        val rideMonitorActor = testKit.createTestProbe[RideMonitorActor.MonitorCommand]()
        val dispatcher = testKit.spawn(
            DispatcherActor(
                List(driver),
                Map(driver.id -> driverActor.ref),
                Map.empty,
                rideMonitorActor.ref,
                blacklistActor.ref,
                bankActor.ref,
                pricingServiceActor.ref
            )
        )
        val passenger = Passenger(1)
        val pickup = Location(1.0, 2.0)
        val dropoff = Location(3.0, 4.0)

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)

        blacklistActor.expectMessage(QueryBlacklist(passenger, dispatcher))

        dispatcher ! DispatcherActor.BlacklistReply(passenger, isBlacklisted = true)

        passengerActor.expectMessage(PassengerActor.RideRejected(pickup, dropoff, 
                            "This passenger was blacklisted, so they cannot request rides"))
        driverActor.expectNoMessage()

    // Rejects duplicate requests while the first ride is pending and can be accepted by the reserved driver.
    private def rejectsDuplicatePendingAndActiveRideRequests(testKit: ActorTestKit): Unit =
        val driver = Driver(DriverId(2), DriverAvailability.Available, Location(0.0, 0.0))
        val driverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val passengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val blacklistActor = testKit.createTestProbe[PassengerBlacklistActor.BlacklistCommand]()
        val bankActor = testKit.createTestProbe[BankActor.BankCommand]()
        val pricingServiceActor = testKit.createTestProbe[PricingServiceActor.PricingCommand]()
        val rideMonitorActor = testKit.createTestProbe[RideMonitorActor.MonitorCommand]()
        val dispatcher = testKit.spawn(
            DispatcherActor(
                List(driver),
                Map(driver.id -> driverActor.ref),
                Map.empty,
                rideMonitorActor.ref,
                blacklistActor.ref,
                bankActor.ref,
                pricingServiceActor.ref
            )
        )
        val passenger = Passenger(2)
        val pickup = Location(1.0, 2.0)
        val dropoff = Location(3.0, 4.0)

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(passenger, dispatcher))

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)
        val pendingRejection = passengerActor.expectMessageType[PassengerActor.RideRejected]
        assert(pendingRejection.message.contains("already has a requested ride"))

        dispatcher ! DispatcherActor.BlacklistReply(passenger, isBlacklisted = false)
        val offer = driverActor.expectMessageType[DriverActor.OfferRequest]
        dispatcher ! DispatcherActor.DriverAccepted(offer.ride)

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)
        val activeRejection = passengerActor.expectMessageType[PassengerActor.RideRejected]
        assert(activeRejection.message.contains("already has a requested ride"))
        blacklistActor.expectNoMessage()

    // Rejects requests without available drivers and verifies the passenger can request a new ride after a failed ride request.
    private def rejectsRideWhenNoDriversAreAvailableAndAllowsRetry(testKit: ActorTestKit): Unit =
        val passengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val blacklistActor = testKit.createTestProbe[PassengerBlacklistActor.BlacklistCommand]()
        val bankActor = testKit.createTestProbe[BankActor.BankCommand]()
        val pricingServiceActor = testKit.createTestProbe[PricingServiceActor.PricingCommand]()
        val rideMonitorActor = testKit.createTestProbe[RideMonitorActor.MonitorCommand]()
        val dispatcher = testKit.spawn(
            DispatcherActor(
                List.empty,
                Map.empty,
                Map.empty,
                rideMonitorActor.ref,
                blacklistActor.ref,
                bankActor.ref,
                pricingServiceActor.ref
            )
        )
        val passenger = Passenger(3)
        val pickup = Location(1.0, 2.0)
        val dropoff = Location(3.0, 4.0)

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(passenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(passenger, isBlacklisted = false)

        passengerActor.expectMessage(
            PassengerActor.RideRejected(pickup, dropoff, "No driver available")
        )

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(passenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(passenger, isBlacklisted = true)
        passengerActor.expectMessage(
            PassengerActor.RideRejected(
                pickup,
                dropoff,
                "This passenger was blacklisted, so they cannot request rides"
            )
        )

    // Offers the ride to the nearest driver even when that driver is listed second.
    private def selectsClosestAvailableDriver(testKit: ActorTestKit): Unit =
        val fartherDriver = Driver(DriverId(5), DriverAvailability.Available, Location(10.0, 0.0))
        val closerDriver = Driver(DriverId(6), DriverAvailability.Available, Location(2.0, 0.0))
        val fartherDriverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val closerDriverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val passengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val blacklistActor = testKit.createTestProbe[PassengerBlacklistActor.BlacklistCommand]()
        val bankActor = testKit.createTestProbe[BankActor.BankCommand]()
        val pricingServiceActor = testKit.createTestProbe[PricingServiceActor.PricingCommand]()
        val rideMonitorActor = testKit.createTestProbe[RideMonitorActor.MonitorCommand]()
        val dispatcher = testKit.spawn(
            DispatcherActor(
                List(fartherDriver, closerDriver),
                Map(
                    fartherDriver.id -> fartherDriverActor.ref,
                    closerDriver.id -> closerDriverActor.ref
                ),
                Map.empty,
                rideMonitorActor.ref,
                blacklistActor.ref,
                bankActor.ref,
                pricingServiceActor.ref
            )
        )
        val passenger = Passenger(5)
        val pickup = Location(1.0, 0.0)
        val dropoff = Location(3.0, 0.0)

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(passenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(passenger, isBlacklisted = false)

        val expectedRide = Ride(
            id = RideId(1),
            passenger = passenger,
            driver = Some(closerDriver.copy(availability = DriverAvailability.Reserved)),
            pickup = pickup,
            dropoff = dropoff
        )
        closerDriverActor.expectMessage(DriverActor.OfferRequest(expectedRide, dispatcher))
        fartherDriverActor.expectNoMessage()

    // Offers the ride to the lower-ID driver when two available drivers are equally close.
    private def selectsLowerIdDriverForEqualDistance(testKit: ActorTestKit): Unit =
        val higherIdDriver = Driver(DriverId(8), DriverAvailability.Available, Location(3.0, 0.0))
        val lowerIdDriver = Driver(DriverId(7), DriverAvailability.Available, Location(-1.0, 0.0))
        val higherIdDriverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val lowerIdDriverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val passengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val blacklistActor = testKit.createTestProbe[PassengerBlacklistActor.BlacklistCommand]()
        val bankActor = testKit.createTestProbe[BankActor.BankCommand]()
        val pricingServiceActor = testKit.createTestProbe[PricingServiceActor.PricingCommand]()
        val rideMonitorActor = testKit.createTestProbe[RideMonitorActor.MonitorCommand]()
        val dispatcher = testKit.spawn(
            DispatcherActor(
                List(higherIdDriver, lowerIdDriver),
                Map(
                    higherIdDriver.id -> higherIdDriverActor.ref,
                    lowerIdDriver.id -> lowerIdDriverActor.ref
                ),
                Map.empty,
                rideMonitorActor.ref,
                blacklistActor.ref,
                bankActor.ref,
                pricingServiceActor.ref
            )
        )
        val passenger = Passenger(6)
        val pickup = Location(1.0, 0.0)
        val dropoff = Location(4.0, 0.0)

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(passenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(passenger, isBlacklisted = false)

        val expectedRide = Ride(
            id = RideId(1),
            passenger = passenger,
            driver = Some(lowerIdDriver.copy(availability = DriverAvailability.Reserved)),
            pickup = pickup,
            dropoff = dropoff
        )
        lowerIdDriverActor.expectMessage(DriverActor.OfferRequest(expectedRide, dispatcher))
        higherIdDriverActor.expectNoMessage()

    // Offers a ride to the first closest driver, then retries with the second closest after rejection.
    private def offersRideToSecondClosestAfterFirstRejects(testKit: ActorTestKit): Unit =
        val closestDriver = Driver(DriverId(9), DriverAvailability.Available, Location(1.0, 0.0))
        val secondClosestDriver = Driver(DriverId(10), DriverAvailability.Available, Location(4.0, 0.0))
        val closestDriverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val secondClosestDriverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val passengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val blacklistActor = testKit.createTestProbe[PassengerBlacklistActor.BlacklistCommand]()
        val bankActor = testKit.createTestProbe[BankActor.BankCommand]()
        val pricingServiceActor = testKit.createTestProbe[PricingServiceActor.PricingCommand]()
        val rideMonitorActor = testKit.createTestProbe[RideMonitorActor.MonitorCommand]()
        val dispatcher = testKit.spawn(
            DispatcherActor(
                List(secondClosestDriver, closestDriver),
                Map(
                    closestDriver.id -> closestDriverActor.ref,
                    secondClosestDriver.id -> secondClosestDriverActor.ref
                ),
                Map.empty,
                rideMonitorActor.ref,
                blacklistActor.ref,
                bankActor.ref,
                pricingServiceActor.ref
            )
        )
        val passenger = Passenger(7)
        val pickup = Location(2.0, 0.0)
        val dropoff = Location(5.0, 0.0)

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(passenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(passenger, isBlacklisted = false)

        val closestOffer = closestDriverActor.expectMessageType[DriverActor.OfferRequest]
        dispatcher ! DispatcherActor.DriverRejected(
            closestOffer.ride.copy(
                driver = Some(closestDriver.copy(availability = DriverAvailability.Available))
            )
        )

        val secondClosestRide = Ride(
            id = RideId(1),
            passenger = passenger,
            driver = Some(secondClosestDriver.copy(availability = DriverAvailability.Reserved)),
            pickup = pickup,
            dropoff = dropoff
        )
        secondClosestDriverActor.expectMessage(DriverActor.OfferRequest(secondClosestRide, dispatcher))

    // Rejects the ride when every available driver rejects its offer.
    private def rejectsRideWhenAllOfferedDriversReject(testKit: ActorTestKit): Unit =
        val firstDriver = Driver(DriverId(11), DriverAvailability.Available, Location(0.0, 0.0))
        val secondDriver = Driver(DriverId(12), DriverAvailability.Available, Location(3.0, 0.0))
        val firstDriverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val secondDriverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val passengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val blacklistActor = testKit.createTestProbe[PassengerBlacklistActor.BlacklistCommand]()
        val bankActor = testKit.createTestProbe[BankActor.BankCommand]()
        val pricingServiceActor = testKit.createTestProbe[PricingServiceActor.PricingCommand]()
        val rideMonitorActor = testKit.createTestProbe[RideMonitorActor.MonitorCommand]()
        val dispatcher = testKit.spawn(
            DispatcherActor(
                List(secondDriver, firstDriver),
                Map(
                    firstDriver.id -> firstDriverActor.ref,
                    secondDriver.id -> secondDriverActor.ref
                ),
                Map.empty,
                rideMonitorActor.ref,
                blacklistActor.ref,
                bankActor.ref,
                pricingServiceActor.ref
            )
        )
        val passenger = Passenger(8)
        val pickup = Location(1.0, 0.0)
        val dropoff = Location(4.0, 0.0)

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(passenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(passenger, isBlacklisted = false)

        val firstOffer = firstDriverActor.expectMessageType[DriverActor.OfferRequest]
        dispatcher ! DispatcherActor.DriverRejected(
            firstOffer.ride.copy(
                driver = Some(firstDriver.copy(availability = DriverAvailability.Available))
            )
        )

        val secondOffer = secondDriverActor.expectMessageType[DriverActor.OfferRequest]
        dispatcher ! DispatcherActor.DriverRejected(
            secondOffer.ride.copy(
                driver = Some(secondDriver.copy(availability = DriverAvailability.Available))
            )
        )

        passengerActor.expectMessage(
            PassengerActor.RideRejected(pickup, dropoff, "No driver available")
        )

    // A rejected driver is restored to Available and can receive a later, independent ride.
    private def keepsRejectedDriverAvailableForAnotherRide(testKit: ActorTestKit): Unit =
        val driver = Driver(DriverId(13), DriverAvailability.Available, Location(0.0, 0.0))
        val driverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val firstPassengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val secondPassengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val blacklistActor = testKit.createTestProbe[PassengerBlacklistActor.BlacklistCommand]()
        val bankActor = testKit.createTestProbe[BankActor.BankCommand]()
        val pricingServiceActor = testKit.createTestProbe[PricingServiceActor.PricingCommand]()
        val rideMonitorActor = testKit.createTestProbe[RideMonitorActor.MonitorCommand]()
        val dispatcher = testKit.spawn(
            DispatcherActor(
                List(driver),
                Map(driver.id -> driverActor.ref),
                Map.empty,
                rideMonitorActor.ref,
                blacklistActor.ref,
                bankActor.ref,
                pricingServiceActor.ref
            )
        )
        val firstPassenger = Passenger(9)
        val secondPassenger = Passenger(10)
        val firstPickup = Location(1.0, 0.0)
        val firstDropoff = Location(2.0, 0.0)
        val secondPickup = Location(3.0, 0.0)
        val secondDropoff = Location(5.0, 0.0)

        dispatcher ! DispatcherActor.RideRequested(
            firstPassenger,
            firstPickup,
            firstDropoff,
            firstPassengerActor.ref
        )
        blacklistActor.expectMessage(QueryBlacklist(firstPassenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(firstPassenger, isBlacklisted = false)

        val firstOffer = driverActor.expectMessageType[DriverActor.OfferRequest]
        dispatcher ! DispatcherActor.DriverRejected(
            firstOffer.ride.copy(
                driver = Some(driver.copy(availability = DriverAvailability.Available))
            )
        )
        firstPassengerActor.expectMessage(
            PassengerActor.RideRejected(firstPickup, firstDropoff, "No driver available")
        )

        dispatcher ! DispatcherActor.RideRequested(
            secondPassenger,
            secondPickup,
            secondDropoff,
            secondPassengerActor.ref
        )
        blacklistActor.expectMessage(QueryBlacklist(secondPassenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(secondPassenger, isBlacklisted = false)

        val secondOffer = driverActor.expectMessageType[DriverActor.OfferRequest]
        assert(secondOffer.ride.id == RideId(2))
        assert(secondOffer.ride.passenger == secondPassenger)

    // An OnRide driver is not offered a new ride for a different passenger.
    private def doesNotAssignActiveDriverToAnotherPassenger(testKit: ActorTestKit): Unit =
        val driver = Driver(DriverId(14), DriverAvailability.Available, Location(0.0, 0.0))
        val driverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val firstPassengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val secondPassengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val blacklistActor = testKit.createTestProbe[PassengerBlacklistActor.BlacklistCommand]()
        val bankActor = testKit.createTestProbe[BankActor.BankCommand]()
        val pricingServiceActor = testKit.createTestProbe[PricingServiceActor.PricingCommand]()
        val rideMonitorActor = testKit.createTestProbe[RideMonitorActor.MonitorCommand]()
        val dispatcher = testKit.spawn(
            DispatcherActor(
                List(driver),
                Map(driver.id -> driverActor.ref),
                Map.empty,
                rideMonitorActor.ref,
                blacklistActor.ref,
                bankActor.ref,
                pricingServiceActor.ref
            )
        )
        val firstPassenger = Passenger(11)
        val secondPassenger = Passenger(12)
        val pickup = Location(1.0, 0.0)
        val dropoff = Location(3.0, 0.0)

        dispatcher ! DispatcherActor.RideRequested(firstPassenger, pickup, dropoff, firstPassengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(firstPassenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(firstPassenger, isBlacklisted = false)

        val firstOffer = driverActor.expectMessageType[DriverActor.OfferRequest]
        dispatcher ! DispatcherActor.DriverAccepted(
            firstOffer.ride.copy(
                driver = Some(driver.copy(availability = DriverAvailability.OnRide))
            )
        )

        dispatcher ! DispatcherActor.RideRequested(secondPassenger, pickup, dropoff, secondPassengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(secondPassenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(secondPassenger, isBlacklisted = false)

        secondPassengerActor.expectMessage(
            PassengerActor.RideRejected(pickup, dropoff, "No driver available")
        )
        driverActor.expectNoMessage()

    // Overlapping eligible requests cannot reserve the same single driver.
    private def assignsOneDriverToOnlyOneOfTwoConcurrentRequests(testKit: ActorTestKit): Unit =
        val driver = Driver(DriverId(15), DriverAvailability.Available, Location(0.0, 0.0))
        val driverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val firstPassengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val secondPassengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val blacklistActor = testKit.createTestProbe[PassengerBlacklistActor.BlacklistCommand]()
        val bankActor = testKit.createTestProbe[BankActor.BankCommand]()
        val pricingServiceActor = testKit.createTestProbe[PricingServiceActor.PricingCommand]()
        val rideMonitorActor = testKit.createTestProbe[RideMonitorActor.MonitorCommand]()
        val dispatcher = testKit.spawn(
            DispatcherActor(
                List(driver),
                Map(driver.id -> driverActor.ref),
                Map.empty,
                rideMonitorActor.ref,
                blacklistActor.ref,
                bankActor.ref,
                pricingServiceActor.ref
            )
        )
        val firstPassenger = Passenger(13)
        val secondPassenger = Passenger(14)
        val pickup = Location(1.0, 0.0)
        val dropoff = Location(3.0, 0.0)

        dispatcher ! DispatcherActor.RideRequested(firstPassenger, pickup, dropoff, firstPassengerActor.ref)
        dispatcher ! DispatcherActor.RideRequested(secondPassenger, pickup, dropoff, secondPassengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(firstPassenger, dispatcher))
        blacklistActor.expectMessage(QueryBlacklist(secondPassenger, dispatcher))

        dispatcher ! DispatcherActor.BlacklistReply(firstPassenger, isBlacklisted = false)
        val firstOffer = driverActor.expectMessageType[DriverActor.OfferRequest]
        assert(firstOffer.ride.passenger == firstPassenger)

        dispatcher ! DispatcherActor.BlacklistReply(secondPassenger, isBlacklisted = false)
        secondPassengerActor.expectMessage(
            PassengerActor.RideRejected(pickup, dropoff, "No driver available")
        )
        driverActor.expectNoMessage()

    // Processes pricing and payment for an accepted ride, then confirms ride completion.
    private def completesAcceptedRideAndProcessesPayment(testKit: ActorTestKit): Unit =
        val closestDriver = Driver(DriverId(3), DriverAvailability.Available, Location(0.0, 0.0))
        val closestDriverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val passengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val blacklistActor = testKit.createTestProbe[PassengerBlacklistActor.BlacklistCommand]()
        val bankActor = testKit.createTestProbe[BankActor.BankCommand]()
        val pricingServiceActor = testKit.createTestProbe[PricingServiceActor.PricingCommand]()
        val rideMonitorActor = testKit.createTestProbe[RideMonitorActor.MonitorCommand]()
        val dispatcher = testKit.spawn(
            DispatcherActor(
                List(closestDriver),
                Map(closestDriver.id -> closestDriverActor.ref),
                Map.empty,
                rideMonitorActor.ref,
                blacklistActor.ref,
                bankActor.ref,
                pricingServiceActor.ref
            )
        )
        val passenger = Passenger(4)
        val pickup = Location(1.0, 0.0)
        val dropoff = Location(4.0, 0.0)
        val fare = 1.5

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(passenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(passenger, isBlacklisted = false)

        val offeredRide = Ride(
            id = RideId(1),
            passenger = passenger,
            driver = Some(closestDriver.copy(availability = DriverAvailability.Reserved)),
            pickup = pickup,
            dropoff = dropoff
        )
        closestDriverActor.expectMessage(DriverActor.OfferRequest(offeredRide, dispatcher))

        val acceptedRide = offeredRide.copy(
            driver = Some(closestDriver.copy(availability = DriverAvailability.OnRide))
        )
        dispatcher ! DispatcherActor.DriverAccepted(acceptedRide)

        val pricingRequest = pricingServiceActor.expectMessageType[PricingServiceActor.PricingRequested]
        dispatcher ! DispatcherActor.PricingReply(pricingRequest.ride, fare)
        bankActor.expectMessage(
            BankActor.PaymentRequested(passenger, closestDriver.id, offeredRide.id, fare, dispatcher)
        )

        dispatcher ! DispatcherActor.PaymentReply(passenger, fare, paid = true)
        rideMonitorActor.expectMessage(
            RideMonitorActor.RideCompleted(
                acceptedRide.copy(state = RideState.Active),
                fare,
                paid = true
            )
        )
        passengerActor.expectMessage(
            PassengerActor.RideCompleted(
                acceptedRide.copy(state = RideState.Active),
                fare,
                paymentSucceeded = true
            )
        )
        closestDriverActor.expectMessage(DriverActor.RideCompleted())
        closestDriverActor.expectNoMessage()

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(passenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(passenger, isBlacklisted = false)

        val nextRide = Ride(
            id = RideId(2),
            passenger = passenger,
            driver = Some(closestDriver.copy(availability = DriverAvailability.Reserved)),
            pickup = pickup,
            dropoff = dropoff
        )
        closestDriverActor.expectMessage(DriverActor.OfferRequest(nextRide, dispatcher))

    // A failed payment still completes the ride, notifies the passenger, and allows a retry.
    private def allowsAnotherRideAfterPaymentFailure(testKit: ActorTestKit): Unit =
        val driver = Driver(DriverId(16), DriverAvailability.Available, Location(0.0, 0.0))
        val driverActor = testKit.createTestProbe[DriverActor.DriverCommand]()
        val passengerActor = testKit.createTestProbe[PassengerActor.Command]()
        val blacklistActor = testKit.createTestProbe[PassengerBlacklistActor.BlacklistCommand]()
        val bankActor = testKit.createTestProbe[BankActor.BankCommand]()
        val pricingServiceActor = testKit.createTestProbe[PricingServiceActor.PricingCommand]()
        val rideMonitorActor = testKit.createTestProbe[RideMonitorActor.MonitorCommand]()
        val dispatcher = testKit.spawn(
            DispatcherActor(
                List(driver),
                Map(driver.id -> driverActor.ref),
                Map.empty,
                rideMonitorActor.ref,
                blacklistActor.ref,
                bankActor.ref,
                pricingServiceActor.ref
            )
        )
        val passenger = Passenger(15)
        val pickup = Location(1.0, 0.0)
        val dropoff = Location(5.0, 0.0)
        val fare = 2.0

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(passenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(passenger, isBlacklisted = false)

        val offer = driverActor.expectMessageType[DriverActor.OfferRequest]
        val activeRide = offer.ride.copy(
            driver = Some(driver.copy(availability = DriverAvailability.OnRide))
        )
        dispatcher ! DispatcherActor.DriverAccepted(activeRide)

        val pricingRequest = pricingServiceActor.expectMessageType[PricingServiceActor.PricingRequested]
        dispatcher ! DispatcherActor.PricingReply(pricingRequest.ride, fare)
        bankActor.expectMessage(
            BankActor.PaymentRequested(passenger, driver.id, offer.ride.id, fare, dispatcher)
        )

        dispatcher ! DispatcherActor.PaymentReply(passenger, fare, paid = false)
        val completedRide = activeRide.copy(state = RideState.Active)
        rideMonitorActor.expectMessage(RideMonitorActor.RideCompleted(completedRide, fare, paid = false))
        passengerActor.expectMessage(
            PassengerActor.RideCompleted(completedRide, fare, paymentSucceeded = false)
        )
        driverActor.expectMessage(DriverActor.RideCompleted())
        driverActor.expectNoMessage()

        dispatcher ! DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor.ref)
        blacklistActor.expectMessage(QueryBlacklist(passenger, dispatcher))
        dispatcher ! DispatcherActor.BlacklistReply(passenger, isBlacklisted = false)

        val nextOffer = driverActor.expectMessageType[DriverActor.OfferRequest]
        assert(nextOffer.ride.id == RideId(2))
        assert(nextOffer.ride.passenger == passenger)
