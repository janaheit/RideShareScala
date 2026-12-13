package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.*
import Assignment2_Actors.actors.DispatcherActor.DispatcherCommand
import akka.actor.typed.ActorRef
import akka.actor.typed.scaladsl.Behaviors
import akka.actor.typed.Behavior

/**
  * The bank actor is responsible for holding internal bank state in its domain object. 
  * Upon request, it transfers money from one account to another and replies to the dispatcher, letting it 
  * know whether the transfer was successful or not.
  */
object BankActor: 

    sealed trait BankCommand

    final case class PaymentRequested(
        passengerId: Passenger, 
        driverId: DriverId, 
        rideId: RideId, 
        transferAmount: Double,
        replyTo: ActorRef[DispatcherCommand]
    ) extends BankCommand

    def apply(accounts: Map[AccountId, Account]): Behavior[BankCommand] = 
        val initialState = Bank(accounts, Set.empty)
        banking(initialState)

    def banking(state: Bank): Behavior[BankCommand] = 
        Behaviors.receive { (context, command) => 
            command match 
                case PaymentRequested(passenger, driverId, rideId, transferAmount, replyTo) => 
                    context.log.info("Payment initiated for {} with {} and {}. Transferring {} euros", rideId, passenger, driverId, transferAmount)
                    state.payRide(rideId, AccountId.PassengerAccount(passenger), AccountId.DriverAccount(driverId), transferAmount) match
                        case Left(reason) => 
                            context.log.warn("Payment failed for {} with {} and {}. Reason: {}", rideId, passenger, driverId, reason)
                            replyTo ! DispatcherActor.PaymentReply(passenger, transferAmount, false)
                            Behaviors.same
                        case Right(updatedState) =>
                            context.log.info("{} for {} with {} successfully paid", rideId, passenger, driverId)
                            replyTo ! DispatcherActor.PaymentReply(passenger, transferAmount, true)
                            banking(updatedState)
        }
