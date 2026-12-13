package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.*
import Assignment2_Actors.actors.DispatcherActor.DispatcherCommand
import akka.actor.typed.ActorRef
import akka.actor.typed.scaladsl.Behaviors
import akka.actor.typed.Behavior

object PricingServiceActor: 

    sealed trait PricingCommand

    final case class PricingRequested(
        ride: Ride,
        replyTo: ActorRef[DispatcherCommand]
    ) extends PricingCommand

    def apply(): Behavior[PricingCommand] = 
        pricing()

    def pricing(): Behavior[PricingCommand] = 
        Behaviors.receive { (context, command) => 
            command match 
                case PricingRequested(ride, replyTo) => 
                    context.log.info("Pricing requested for {}", ride.id)
                    // hardcoded 10 euros for every ride atm
                    replyTo ! DispatcherActor.PricingReply(ride, 10.0)
                    Behaviors.same
        }
