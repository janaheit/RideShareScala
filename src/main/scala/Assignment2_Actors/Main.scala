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
import akka.protobufv3.internal.MapEntry

object SimulationSetup: 
    def apply() : Behavior[NotUsed] = 
        Behaviors.setup { context => 

            val driver1 = Driver(DriverId(1), DriverAvailability.Available, Location(10, 10))
            val driverActor1 = context.spawn(DriverActor(driver1, (ride) => 
                        if ride.id == RideId(1) then false else true
                ), "driver-1")

            // far away but available
            val driver2 = Driver(DriverId(2), DriverAvailability.Available, Location(1000, 1000))
            val driverActor2 = context.spawn(DriverActor(driver2, (ride) => 
                        if ride.id == RideId(3) then true else false
                ), "driver-2")

            val passenger1 = context.spawn(PassengerActor(Passenger(1)), "passenger-1")
            val passenger2 = context.spawn(PassengerActor(Passenger(2)), "passenger-2")
            
            val initialDrivers = List(driver1, driver2)
            val driverMap: Map[DriverId, ActorRef[DriverActor.DriverCommand]]= 
                Map(
                    (DriverId(1), driverActor1),
                    (DriverId(2), driverActor2),
                    )
            val rideMonitor = context.spawn(RideMonitorActor(), "rideMonitor")
            val blacklist = context.spawn(PassengerBlacklistActor(Set.empty), "blacklist")
            val accounts = Map(
                // passenger can pay
                (AccountId.PassengerAccount(Passenger(1)), Account(AccountId.PassengerAccount(Passenger(1)), 10.0)),
                (AccountId.DriverAccount(DriverId(1)), Account(AccountId.DriverAccount(DriverId(1)), 0.0)),

                // passenger without money 
                (AccountId.PassengerAccount(Passenger(2)), Account(AccountId.PassengerAccount(Passenger(2)), 0.0)),
                (AccountId.DriverAccount(DriverId(2)), Account(AccountId.DriverAccount(DriverId(2)), 0.0))
            
            )
            val bank = context.spawn(BankActor(accounts), "bank")
            val pricingService = context.spawn(PricingServiceActor(), "pricingService")
            
            val dispatcher = context.spawn(DispatcherActor(initialDrivers, driverMap, Map.empty, rideMonitor, blacklist, bank, pricingService), "dispatcher")


            // this one will be rejected by driver1
            passenger1 ! PassengerActor.RequestRide(Location(1.0, 1.0), Location(4.0, 4.0), dispatcher)
            // Expected: passenger 1 already has a requested ride
            passenger1 ! PassengerActor.RequestRide(Location(2.0, 1.0), Location(4.0, 4.0), dispatcher)
            
            // wait a bit until driver1 rejected ride 1, then let passenger 1 request another ride and let driver 1 accept
            // this will be ride with id 2
            // this one will be successful 
            context.scheduleOnce(
                300.millis,
                passenger1,
                PassengerActor.RequestRide(Location(2.0, 1.0), Location(5.0, 5.0), dispatcher)
            )

            // let passenger without money request ride
            // expected: driver 2 accepts, no money paid
            context.scheduleOnce(
                300.millis,
                passenger2,
                PassengerActor.RequestRide(Location(10.0, 1.0), Location(100.0, 5.0), dispatcher)
            )

            // schedule summary when everything should be done
            context.scheduleOnce(
                2.seconds,
                rideMonitor,
                RideMonitorActor.LogTotalRides()
            )
            context.scheduleOnce(
                2.seconds,
                rideMonitor,
                RideMonitorActor.LogTotalSales()
            )

            Behaviors.empty
            }

@main
def runSimulation() : Unit =
    val system: ActorSystem[NotUsed] = ActorSystem(SimulationSetup(), "UberSimulation")
    
    // Keep the JVM alive long enough for asynchronous messages to finish, then shut down cleanly
    Thread.sleep(3000)
    system.terminate()
    Await.ready(system.whenTerminated, 5.seconds)
