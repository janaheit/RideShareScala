package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.*
import akka.actor.typed.*
import akka.actor.typed.scaladsl.Behaviors
import akka.actor.typed.scaladsl.ActorContext
import Assignment2_Actors.actors.DispatcherActor.DispatcherCommand

object PassengerActor: 

    // Defining all the commands/messages that this actor will accept
    sealed trait Command 

    final case class RequestRide(
        pickup: Location, 
        dropoff: Location, 
        replyTo: ActorRef[DispatcherCommand]
    ) extends Command

    final case class RideCompleted(
        ride: Ride,
        cost: Double, 
        paymentSucceeded: Boolean
    ) extends Command

    final case class RideRejected(
        pickup: Location,
        dropoff: Location,
        message: String
    ) extends Command
    
    def apply(passenger: Passenger): Behavior[Command] = 
        Behaviors.receive { (context, command) => 
            command match
                case RideRejected(pickup, dropoff, message) => 
                    context.log.info("Passenger {} informed: ride from {} to {} was rejected. {}",
                    passenger.id, pickup, dropoff, message)
                    Behaviors.same
                case RideCompleted(ride, cost, paymentSucceeded) => 
                    context.log.info("Passenger {} informed: ride {} with driver {} was completed. Fare {} - payment ",
                    passenger.id, ride.id, ride.driver.get.id, cost, if paymentSucceeded then "successful" else "failed")
                    Behaviors.same
                case RequestRide(pickup, dropoff, replyTo) => 
                    context.log.info("Passenger {} requests ride from {} to {}", passenger.id, pickup, dropoff)
                    replyTo ! DispatcherActor.RideRequested(passenger, pickup, dropoff, context.self)
                    Behaviors.same
        }