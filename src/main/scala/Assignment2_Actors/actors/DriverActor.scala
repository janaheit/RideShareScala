package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.Driver
import Assignment2_Actors.domain_objects.Ride
import akka.actor.typed.ActorRef
import Assignment2_Actors.domain_objects.*
import akka.actor.typed.Behavior
import akka.actor.typed.scaladsl.Behaviors
import Assignment2_Actors.actors.DispatcherActor.DriverAccepted
import Assignment2_Actors.actors.DispatcherActor.DriverRejected

/**
  * The DriverActor can accept or reject rides based on previously defined rules (acceptOffer).
  * It replies to the dispatcher with its response.
  */
object DriverActor: 

    sealed trait DriverCommand

    final case class OfferRequest(
        ride: Ride,
        replyTo: ActorRef[DispatcherActor.DispatcherCommand]

    ) extends DriverCommand

    final case class RideCompleted() extends DriverCommand

    def apply(
        driver: Driver,
        acceptOffer: Ride => Boolean
    ): Behavior[DriverCommand] = 
        driving(driver, acceptOffer)

    private def driving(driver: Driver, acceptOffer: Ride => Boolean) : Behavior[DriverCommand] =
        Behaviors.receive { (context, message) => 
            message match
                case RideCompleted() => 
                    driver.completeRide() match
                        case Left(reason) => 
                            context.log.error("Driver could not complete its ride: {}", reason)
                            Behaviors.same
                        case Right(updatedDriver) =>
                            context.log.info("Made driver available for future requests")
                            driving(updatedDriver, acceptOffer)
                case OfferRequest(ride, replyTo) => 
                    context.log.info("Ride offer arrived for ride {} with passenger {}, starting process", ride.id, ride.passenger)
                    // means the driver was reserved through dispatcher 
                    driver.reserveDriver() match
                        case Left(reason) => 
                            context.log.error("Driver could not change its status to reserved, because {}", reason)
                            Behaviors.same
                        case Right(updatedDriver) => 
                            if acceptOffer(ride) then 
                                updatedDriver.acceptRide() match
                                    case Left(reason) => 
                                        // todo 
                                        context.log.error("Ride could not be accepted, because {}", reason)
                                        Behaviors.same
                                    case Right(finalDriver) => 
                                        val updatedRide = ride.copy(driver = Some(finalDriver))
                                        context.log.info("Accepting offer for ride {} with passenger {}", updatedRide.id, updatedRide.passenger.id)
                                        replyTo ! DriverAccepted(updatedRide)
                                        driving(finalDriver, acceptOffer)
                            else 
                                updatedDriver.rejectRide() match
                                    case Left(reason) => 
                                        context.log.error("Ride could not be rejected, because {}", reason)
                                        Behaviors.same
                                    case Right(finalDriver) =>
                                        val updatedRide = ride.copy(driver = Some(finalDriver))
                                        context.log.info("Rejecting offer for ride {} with passenger {}", updatedRide.id, updatedRide.passenger.id)
                                        replyTo ! DriverRejected(updatedRide)
                                        driving(finalDriver, acceptOffer)        
            }