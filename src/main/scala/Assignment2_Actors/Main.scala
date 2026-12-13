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

            // Scenario 5 setup: gets a different setup in order to demonstrate how multiple passengers
            // are competing for one driver
            val scenario5Driver = Driver(DriverId(20), DriverAvailability.Available, Location(50.0, 50.0))
            val scenario5DriverActor = context.spawn(
                DriverActor(scenario5Driver, _ => true),
                "scenario-5-driver"
            )
            val scenario5Passenger1Details = Passenger(20)
            val scenario5Passenger2Details = Passenger(21)
            val scenario5Passenger1 = context.spawn(
                PassengerActor(scenario5Passenger1Details),
                "scenario-5-passenger-1"
            )
            val scenario5Passenger2 = context.spawn(
                PassengerActor(scenario5Passenger2Details),
                "scenario-5-passenger-2"
            )
            val scenario5RideMonitor = context.spawn(RideMonitorActor(), "scenario-5-ride-monitor")
            val scenario5Blacklist = context.spawn(
                PassengerBlacklistActor(Set.empty),
                "scenario-5-blacklist"
            )
            val scenario5Accounts = Map(
                AccountId.PassengerAccount(scenario5Passenger1Details) ->
                    Account(AccountId.PassengerAccount(scenario5Passenger1Details), 10.0),
                AccountId.PassengerAccount(scenario5Passenger2Details) ->
                    Account(AccountId.PassengerAccount(scenario5Passenger2Details), 10.0),
                AccountId.DriverAccount(scenario5Driver.id) ->
                    Account(AccountId.DriverAccount(scenario5Driver.id), 0.0)
            )
            val scenario5Bank = context.spawn(BankActor(scenario5Accounts), "scenario-5-bank")
            val scenario5Pricing = context.spawn(PricingServiceActor(), "scenario-5-pricing")
            val scenario5Dispatcher = context.spawn(
                DispatcherActor(
                    List(scenario5Driver),
                    Map(scenario5Driver.id -> scenario5DriverActor),
                    Map.empty,
                    scenario5RideMonitor,
                    scenario5Blacklist,
                    scenario5Bank,
                    scenario5Pricing
                ),
                "scenario-5-dispatcher"
            )

            // Scenario 5: both eligible passengers request at once, but only one driver exists.
            // The first request reserves the driver; the other must receive "No driver available".
            context.log.info("Scenario 5 scheduled: two passengers compete for one driver")
            val scenario5Pickup = Location(50.0, 50.0)
            val scenario5Dropoff = Location(54.0, 50.0)
            context.scheduleOnce(
                100.millis,
                scenario5Passenger1,
                PassengerActor.RequestRide(scenario5Pickup, scenario5Dropoff, scenario5Dispatcher)
            )
            context.scheduleOnce(
                100.millis,
                scenario5Passenger2,
                PassengerActor.RequestRide(scenario5Pickup, scenario5Dropoff, scenario5Dispatcher)
            )

            // Both dispatchers should finish their rides before printing monitoring summaries.
            context.scheduleOnce(3.seconds, rideMonitor, RideMonitorActor.LogTotalRides())
            context.scheduleOnce(3.seconds, rideMonitor, RideMonitorActor.LogTotalSales())
            context.scheduleOnce(1.second, scenario5RideMonitor, RideMonitorActor.LogTotalRides())
            context.scheduleOnce(1.second, scenario5RideMonitor, RideMonitorActor.LogTotalSales())

            Behaviors.empty
        }

@main
def runSimulation(): Unit =
    val system: ActorSystem[NotUsed] = ActorSystem(SimulationSetup(), "UberSimulation")

    // Allow scheduled requests, ride completion, payment, and monitoring messages to finish.
    Thread.sleep(4000)
    system.terminate()
    Await.ready(system.whenTerminated, 5.seconds)
