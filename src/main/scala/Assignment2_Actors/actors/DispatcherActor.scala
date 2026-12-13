package Assignment2_Actors.actors

import akka.actor.typed.Behavior
import Assignment2_Actors.domain_objects.*
import akka.actor.typed.scaladsl.Behaviors
import akka.actor.typed.ActorRef
import akka.actor.typed.scaladsl.ActorContext
import scala.concurrent.duration.DurationInt
import Assignment2_Actors.actors.PassengerActor.RideRejected
import Assignment2_Actors.actors.BankActor.PaymentRequested
import Assignment2_Actors.actors.DriverActor.RideCompleted


object DispatcherActor: 

    sealed trait DispatcherCommand

    final case class RideRequested(
        passenger: Passenger,
        pickup: Location, 
        dropoff: Location,
        replyTo: ActorRef[PassengerActor.Command]

    ) extends DispatcherCommand

    final case class DriverRejected(
        ride: Ride
    ) extends DispatcherCommand

    final case class DriverAccepted(
        ride: Ride
    ) extends DispatcherCommand

    final case class RideEnded(
        ride: Ride
    ) extends DispatcherCommand

    final case class PricingReply(
        ride: Ride,
        cost: Double
    ) extends DispatcherCommand

    final case class BlacklistReply(
        passenger: Passenger, 
        isBlacklisted: Boolean
    ) extends DispatcherCommand

    final case class PaymentReply(
        passenger: Passenger, 
        cost: Double,
        paid: Boolean
    ) extends DispatcherCommand

    def apply(
        drivers: List[Driver],
        driverActorsById: Map[DriverId, ActorRef[DriverActor.DriverCommand]],
        passengerActorsByRideId: Map[RideId, ActorRef[PassengerActor.Command]],
        rideMonitor: ActorRef[RideMonitorActor.MonitorCommand], 
        blacklist: ActorRef[PassengerBlacklistActor.BlacklistCommand],
        bank: ActorRef[BankActor.BankCommand],
        pricingService: ActorRef[PricingServiceActor.PricingCommand]
    ): Behavior[DispatcherCommand] = 
        val initialState = DispatchState(drivers, 1, Map.empty, Map.empty)
        runningUber(initialState, driverActorsById, passengerActorsByRideId, rideMonitor, blacklist, bank, pricingService)

    private def runningUber(state: DispatchState, driverActorsById: Map[DriverId, ActorRef[DriverActor.DriverCommand]],
                            passengerActorsByRideId: Map[RideId, ActorRef[PassengerActor.Command]],
                            rideMonitor: ActorRef[RideMonitorActor.MonitorCommand], 
                            blacklist: ActorRef[PassengerBlacklistActor.BlacklistCommand],
                            bank: ActorRef[BankActor.BankCommand],
                            pricingService: ActorRef[PricingServiceActor.PricingCommand]) : Behavior[DispatcherCommand] =
        Behaviors.receive { (context, message) => 
            message match
                case BlacklistReply(passenger, isBlacklisted) => 
                    state.getPendingRequestFor(passenger) match
                        case Left(reason) => 
                            context.log.error("Something went wrong in the ride process - after BlacklistReply: {}", reason)
                            Behaviors.same
                        case Right(ride) =>
                            if isBlacklisted then 
                                context.log.warn("Ride request from passenger {} cannot be treated because passenger is blacklisted", passenger.id)
                                // inform passenger that they cannot ask for a ride because they are blacklisted
                                // remove pendingRequest
                                val passengerActor = passengerActorsByRideId.get(ride.id)
                                context.log.info("Informing passenger {} of failure", passenger)
                                passengerActor.get ! RideRejected(ride.pickup, ride.dropoff, "This passenger was blacklisted, so they cannot request rides")
                                val updatedState = state.removePendingRideForPassenger(passenger)
                                // new behavior: pending ride removed from state and map
                                runningUber(updatedState, driverActorsById, passengerActorsByRideId = passengerActorsByRideId.removed(ride.id), rideMonitor, blacklist, bank, pricingService)
                            else 
                                context.log.info("Ride {} processing continues, passenger is not blacklisted", ride.id)
                                pickAndReserveDriverAndOfferRideToDriver(state, driverActorsById, passengerActorsByRideId, rideMonitor, blacklist, bank, pricingService,ride, context)

                case RideRequested(passenger, pickup, dropoff, replyTo) => 
                    context.log.info("Ride request from passenger {} arrived, starting process", passenger.id)
                    
                    // create ride first (which automatically adds it as pending ride too)
                    state.createRide(passenger, pickup, dropoff) match
                        case Left(reason) => 
                            context.log.info("Failed to create ride for passenger {}, informing passenger. Reason: {}.", passenger.id, reason)
                            replyTo ! PassengerActor.RideRejected(pickup, dropoff, reason)
                            Behaviors.same
                        case Right(ride, updatedState) => 
                            context.log.info("Ride {} created for passenger {}", ride.id, passenger.id)
                            // add passenger actor to map, so it can be queried later
                            val updatedPassengerActorsByRideId = passengerActorsByRideId.updated(ride.id, replyTo)
                            context.log.info("Checking passenger blacklist for passenger {}", passenger)
                            blacklist ! PassengerBlacklistActor.QueryBlacklist(passenger, context.self)
                            runningUber(updatedState, driverActorsById, updatedPassengerActorsByRideId, rideMonitor, blacklist, bank, pricingService)
        
                case DriverRejected(ride) => 
                    context.log.info("Rejection arrived from driver {}, checking other drivers' availability", ride.driver)
                    state.rejectRideForDriver(ride) match
                        case Left(reason) => 
                            context.log.error("Ride request {} from passenger {} failed, informing passenger. Reason: {}.", ride.id, ride.passenger.id, reason)
                            val replyTo = passengerActorsByRideId.get(ride.id).get
                            replyTo ! PassengerActor.RideRejected(ride.pickup, ride.dropoff, reason)
                            val updatedPassengerActorsByRideId = passengerActorsByRideId.removed(ride.id)
                            runningUber(state.removePendingRideForPassenger(ride.passenger), driverActorsById, updatedPassengerActorsByRideId, rideMonitor, blacklist, bank, pricingService)
                        case Right(newState) => 
                            pickAndReserveDriverAndOfferRideToDriver(newState, driverActorsById, passengerActorsByRideId, rideMonitor,blacklist, bank, pricingService, ride, context)
                case DriverAccepted(ride) => 
                    context.log.info("Driver accepted ride {}, starting ride", ride)
                    state.startRideOfPassengerWithDriver(ride.passenger, ride.driver.get.id) match
                        case Left(reason) => 
                            context.log.error("Something went wrong after driver accepted: {}", reason)
                            Behaviors.same
                        case Right(updatedState) => 
                            // NOTE: 300 milliseconds every ride!!! 
                            val duration = 300.millis
                            context.scheduleOnce(duration, context.self, RideEnded(ride))
                            runningUber(updatedState, driverActorsById, passengerActorsByRideId, rideMonitor, blacklist, bank, pricingService)
                case RideEnded(ride) => 
                    // request pricing from pricing service
                    context.log.info("{} ended. Calling pricing service for fare", ride)
                    pricingService ! PricingServiceActor.PricingRequested(ride, context.self)
                    Behaviors.same
                case PricingReply(ride, cost) => 
                    context.log.info("Got fare for ride {}: {}", ride.id, cost)
                    state.getPendingRequestFor(ride.passenger) match
                        case Left(reason) =>
                            context.log.error("Something went wrong in getting pending request for {} after ride ended", ride)
                            Behaviors.same 
                        case Right(updatedRide) =>
                            context.log.info("Calling payment service for ride {}", ride.id, cost)
                            bank ! PaymentRequested(updatedRide.passenger, updatedRide.driver.get.id, updatedRide.id, cost, context.self)
                            Behaviors.same   
                case PaymentReply(passenger, cost, paid) =>
                    state.getPendingRequestFor(passenger) match
                        case Left(reason) => 
                            context.log.error("Something went wrong in getting the pending request after payment reply. Reason {}", reason)
                            Behaviors.same
                        case Right(ride) =>
                            context.log.info("Payment {} for ride {}: {} Euros", if paid then "successful" else "failed", ride.id, cost)
                            // passenger and driver have to be marked available
                            state.endRide(ride) match 
                                case Left(reason) => 
                                    context.log.error("Something went wrong in ride completion, {}", reason)
                                    Behaviors.same
                                case Right(updatedState) => 
                                    context.log.info("Ride {} completed. Sending info to monitorService and passenger")
                                    rideMonitor ! RideMonitorActor.RideCompleted(ride, cost, paid)
                                    val passengerActor = passengerActorsByRideId.get(ride.id).get
                                    passengerActor ! PassengerActor.RideCompleted(ride, cost, paid)
                                    val driverActor = driverActorsById.get(ride.driver.get.id).get 
                                    driverActor ! DriverActor.RideCompleted()
                                    // remove ride from passengerActorsByRideId
                                    runningUber(updatedState, driverActorsById, passengerActorsByRideId = passengerActorsByRideId.removed(ride.id), rideMonitor, blacklist, bank, pricingService)
                }

    private def pickAndReserveDriverAndOfferRideToDriver(
        state: DispatchState, driverActorsById: Map[DriverId, ActorRef[DriverActor.DriverCommand]], 
        passengerActorsByRideId:  Map[RideId, ActorRef[PassengerActor.Command]],
        rideMonitor: ActorRef[RideMonitorActor.MonitorCommand],
        blacklist: ActorRef[PassengerBlacklistActor.BlacklistCommand],
        bank: ActorRef[BankActor.BankCommand],
        pricingService: ActorRef[PricingServiceActor.PricingCommand],
        ride: Ride, context: ActorContext[DispatcherCommand]) : Behavior[DispatcherCommand] =
        context.log.info("Finding closest driver for ride {}", ride.id)
        state.reserveClosestDriver(ride) match
            case Left(reason) =>
                context.log.info("Ride request {} from passenger {} failed, informing passenger. Reason: {}.", ride.id, ride.passenger.id, reason)
                val replyTo = passengerActorsByRideId.get(ride.id).get
                replyTo ! PassengerActor.RideRejected(ride.pickup, ride.dropoff, reason)
                val updatedPassengerActorsByRideId = passengerActorsByRideId.removed(ride.id)
                runningUber(state.markPassengerAvailable(ride.passenger), driverActorsById, updatedPassengerActorsByRideId, rideMonitor, blacklist, bank, pricingService)
            case Right((rideFinal, finalState)) =>
                context.log.info("Closest driver located. Ride {} will be offered to driver {}", rideFinal.id, rideFinal.driver.get.id)
                // todo too many optionals 
                var driverActor = driverActorsById.get(rideFinal.driver.get.id).get 
                driverActor ! DriverActor.OfferRequest(rideFinal, context.self)
                runningUber(finalState, driverActorsById, passengerActorsByRideId, rideMonitor, blacklist, bank, pricingService)
