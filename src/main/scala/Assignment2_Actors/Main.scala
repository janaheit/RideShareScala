package Assignment2_Actors

import Assignment2_Actors.actors.*
import Assignment2_Actors.domain_objects.*
import akka.actor.typed.scaladsl.Behaviors
import akka.actor.typed.ActorRef
import akka.actor.typed.Behavior
import akka.NotUsed
import akka.actor.typed.ActorSystem
import scala.concurrent.Await
import scala.concurrent.duration.DurationInt

object SimulationSetup:
    def apply(): Behavior[NotUsed] =
        Behaviors.setup { context =>
            // Driver 1 rejects the first ride, then accepts later offers.
            val driver1 = Driver(DriverId(1), DriverAvailability.Available, Location(0.0, 0.0))
            val driverActor1 = context.spawn(
                DriverActor(driver1, ride => ride.id != RideId(1)),
                "driver-1"
            )

            // Driver 2 accepts the first ride. Later requests are routed to drivers 3 and 4 instead.
            val driver2 = Driver(DriverId(2), DriverAvailability.Available, Location(10.0, 0.0))
            val driverActor2 = context.spawn(
                DriverActor(driver2, ride => ride.id == RideId(1)),
                "driver-2"
            )

            val driver3 = Driver(DriverId(3), DriverAvailability.Available, Location(20.0, 0.0))
            val driverActor3 = context.spawn(DriverActor(driver3, _ => true), "driver-3")

            val driver4 = Driver(DriverId(4), DriverAvailability.Available, Location(21.0, 0.0))
            val driverActor4 = context.spawn(DriverActor(driver4, _ => true), "driver-4")

            val passenger1Details = Passenger(1)
            val passenger2Details = Passenger(2)
            val passenger3Details = Passenger(3)
            val passenger1 = context.spawn(PassengerActor(passenger1Details), "passenger-1")
            val passenger2 = context.spawn(PassengerActor(passenger2Details), "passenger-2")
            val passenger3 = context.spawn(PassengerActor(passenger3Details), "passenger-blacklisted")

            val drivers = List(driver1, driver2, driver3, driver4)
            val driverActors: Map[DriverId, ActorRef[DriverActor.DriverCommand]] = Map(
                driver1.id -> driverActor1,
                driver2.id -> driverActor2,
                driver3.id -> driverActor3,
                driver4.id -> driverActor4
            )

            val rideMonitor = context.spawn(RideMonitorActor(), "ride-monitor")
            val blacklist = context.spawn(
                PassengerBlacklistActor(Set(passenger3Details)),
                "passenger-blacklist"
            )
            val accounts = Map(
                AccountId.PassengerAccount(passenger1Details) ->
                    Account(AccountId.PassengerAccount(passenger1Details), 10.0),
                AccountId.PassengerAccount(passenger2Details) ->
                    Account(AccountId.PassengerAccount(passenger2Details), 0.0),
                AccountId.DriverAccount(driver1.id) -> Account(AccountId.DriverAccount(driver1.id), 0.0),
                AccountId.DriverAccount(driver2.id) -> Account(AccountId.DriverAccount(driver2.id), 0.0),
                AccountId.DriverAccount(driver3.id) -> Account(AccountId.DriverAccount(driver3.id), 0.0),
                AccountId.DriverAccount(driver4.id) -> Account(AccountId.DriverAccount(driver4.id), 0.0)
            )
            val bank = context.spawn(BankActor(accounts), "bank")
            val pricingService = context.spawn(PricingServiceActor(), "pricing-service")
            val dispatcher = context.spawn(
                DispatcherActor(drivers, driverActors, Map.empty, rideMonitor, blacklist, bank, pricingService),
                "dispatcher"
            )

            val firstPickup = Location(0.0, 0.0)
            val firstDropoff = Location(4.0, 0.0)

            // Scenario 1: the closest driver rejects; the next-closest driver accepts.
            // The immediate duplicate request is rejected while passenger 1's first ride is pending.
            context.log.info("Scenario 1: driver rejection and fallback; duplicate request rejection")
            passenger1 ! PassengerActor.RequestRide(firstPickup, firstDropoff, dispatcher)
            passenger1 ! PassengerActor.RequestRide(firstPickup, firstDropoff, dispatcher)

            // Scenario 2: the blacklist rejects passenger 3 before a driver is offered the ride.
            context.log.info("Scenario 2 scheduled: blacklisted passenger rejection")
            context.scheduleOnce(
                100.millis,
                passenger3,
                PassengerActor.RequestRide(firstPickup, firstDropoff, dispatcher)
            )

            // Scenario 3: two passengers request rides at the same time. Driver 3 takes one,
            // then driver 4 takes the other; passenger 1 can pay and passenger 2 cannot.
            context.log.info("Scenario 3 scheduled: concurrent requests with successful and failed payments")
            val concurrentPickup = Location(20.0, 0.0)
            val concurrentDropoff = Location(24.0, 0.0)
            context.scheduleOnce(
                800.millis,
                passenger1,
                PassengerActor.RequestRide(concurrentPickup, concurrentDropoff, dispatcher)
            )
            context.scheduleOnce(
                800.millis,
                passenger2,
                PassengerActor.RequestRide(concurrentPickup, concurrentDropoff, dispatcher)
            )

            // Scenario 4: after passenger 2's failed payment, allow them to request another ride.
            // Driver 1 rejected passenger 1's first offer and is still available for this request.
            context.log.info("Scenario 4 scheduled: passenger retries after failed payment")
            context.scheduleOnce(
                1800.millis,
                passenger2,
                PassengerActor.RequestRide(firstPickup, firstDropoff, dispatcher)
            )

            // This simulation has no unanswered-offer timeout: a missing driver reply leaves the
            // request pending and the reserved driver unavailable, matching DispatcherActor's behavior.
            // See the separate one-driver dispatcher scenario below for a no-driver-available rejection.
            val contentionDriver = Driver(DriverId(20), DriverAvailability.Available, Location(50.0, 50.0))
            val contentionDriverActor = context.spawn(
                DriverActor(contentionDriver, _ => true),
                "contention-driver"
            )
            val contentionPassenger1Details = Passenger(20)
            val contentionPassenger2Details = Passenger(21)
            val contentionPassenger1 = context.spawn(
                PassengerActor(contentionPassenger1Details),
                "contention-passenger-1"
            )
            val contentionPassenger2 = context.spawn(
                PassengerActor(contentionPassenger2Details),
                "contention-passenger-2"
            )
            val contentionRideMonitor = context.spawn(RideMonitorActor(), "contention-ride-monitor")
            val contentionBlacklist = context.spawn(
                PassengerBlacklistActor(Set.empty),
                "contention-blacklist"
            )
            val contentionAccounts = Map(
                AccountId.PassengerAccount(contentionPassenger1Details) ->
                    Account(AccountId.PassengerAccount(contentionPassenger1Details), 10.0),
                AccountId.PassengerAccount(contentionPassenger2Details) ->
                    Account(AccountId.PassengerAccount(contentionPassenger2Details), 10.0),
                AccountId.DriverAccount(contentionDriver.id) ->
                    Account(AccountId.DriverAccount(contentionDriver.id), 0.0)
            )
            val contentionBank = context.spawn(BankActor(contentionAccounts), "contention-bank")
            val contentionPricing = context.spawn(PricingServiceActor(), "contention-pricing")
            val contentionDispatcher = context.spawn(
                DispatcherActor(
                    List(contentionDriver),
                    Map(contentionDriver.id -> contentionDriverActor),
                    Map.empty,
                    contentionRideMonitor,
                    contentionBlacklist,
                    contentionBank,
                    contentionPricing
                ),
                "contention-dispatcher"
            )

            // Scenario 5: both eligible passengers request at once, but only one driver exists.
            // The first request reserves the driver; the other must receive "No driver available".
            context.log.info("Scenario 5 scheduled: two passengers compete for one driver")
            val contentionStarter = context.spawn(
                ConcurrentRequestStarter(
                    contentionDispatcher,
                    contentionPassenger1Details,
                    contentionPassenger1,
                    contentionPassenger2Details,
                    contentionPassenger2
                ),
                "contention-request-starter"
            )
            context.scheduleOnce(100.millis, contentionStarter, ConcurrentRequestStarter.Start)

            // Both dispatchers should finish their rides before printing monitoring summaries.
            context.scheduleOnce(3.seconds, rideMonitor, RideMonitorActor.LogTotalRides())
            context.scheduleOnce(3.seconds, rideMonitor, RideMonitorActor.LogTotalSales())
            context.scheduleOnce(1.second, contentionRideMonitor, RideMonitorActor.LogTotalRides())
            context.scheduleOnce(1.second, contentionRideMonitor, RideMonitorActor.LogTotalSales())

            Behaviors.empty
        }

// Sends a pair of overlapping dispatcher requests from one actor turn to make the one-driver
// contention scenario repeatable. Passenger actors remain the reply recipients.
private object ConcurrentRequestStarter:
    sealed trait Command
    case object Start extends Command

    def apply(
        dispatcher: ActorRef[DispatcherActor.DispatcherCommand],
        firstPassenger: Passenger,
        firstReplyTo: ActorRef[PassengerActor.Command],
        secondPassenger: Passenger,
        secondReplyTo: ActorRef[PassengerActor.Command]
    ): Behavior[Command] =
        Behaviors.receiveMessage {
            case Start =>
                val pickup = Location(50.0, 50.0)
                val dropoff = Location(54.0, 50.0)
                dispatcher ! DispatcherActor.RideRequested(firstPassenger, pickup, dropoff, firstReplyTo)
                dispatcher ! DispatcherActor.RideRequested(secondPassenger, pickup, dropoff, secondReplyTo)
                Behaviors.stopped
        }

@main
def runSimulation(): Unit =
    val system: ActorSystem[NotUsed] = ActorSystem(SimulationSetup(), "UberSimulation")

    // Allow scheduled requests, ride completion, payment, and monitoring messages to finish.
    Thread.sleep(4000)
    system.terminate()
    Await.ready(system.whenTerminated, 5.seconds)
