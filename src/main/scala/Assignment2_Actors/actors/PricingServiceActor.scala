package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.*
import Assignment2_Actors.actors.DispatcherActor.DispatcherCommand
import akka.actor.typed.ActorRef
import akka.actor.typed.scaladsl.Behaviors
import akka.actor.typed.Behavior

/**
  * The Pricing service determines the fare of a ride based on its pricing formula. 
  * Here, each meter traveled costs 50 cents. 
  */ 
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
                    val price = calculatePrice(ride)
                    context.log.info("Price for ride {} is {}", price)
                    replyTo ! DispatcherActor.PricingReply(ride, price)
                    Behaviors.same
        }

    /**
     * Calculates ride fare based on distance of the ride. Each meter costs 0.5 Euros.
     * fare = distance in meters * 0.5
     * @param ride
     * @return fare in euros 
     */
    private def calculatePrice(ride: Ride) : Double = 
        val distance = ride.pickup.distanceTo(ride.dropoff)
        distance * 0.5


