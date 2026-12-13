package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.Passenger
import akka.actor.typed.Behavior
import akka.actor.typed.scaladsl.Behaviors
import akka.actor.typed.ActorRef

/**
  * The PassengerBlacklistActor simply checks its internal passenger blacklist and replies to the 
  * dispatcher with its result. It has no changing state: the blacklist is provided upon creation and never changes.
  */
object PassengerBlacklistActor:

    sealed trait BlacklistCommand

    final case class QueryBlacklist(
        passenger: Passenger,
        replyTo: ActorRef[DispatcherActor.DispatcherCommand]
    ) extends BlacklistCommand

    def apply(blacklist: Set[Passenger]): Behavior[BlacklistCommand] = 
        blacklisting(blacklist)

    def blacklisting(blacklist: Set[Passenger]): Behavior[BlacklistCommand] = 
        Behaviors.receive { (context, command) =>
            command match
                case QueryBlacklist(passenger, replyTo) => 
                    if blacklist.contains(passenger) then 
                        context.log.warn("Passenger {} found in blacklist", passenger)
                        replyTo ! DispatcherActor.BlacklistReply(passenger, true)
                        Behaviors.same
                    else 
                        context.log.info("Passenger {} is not blacklisted", passenger)
                        replyTo ! DispatcherActor.BlacklistReply(passenger, false)
                        Behaviors.same
        }


