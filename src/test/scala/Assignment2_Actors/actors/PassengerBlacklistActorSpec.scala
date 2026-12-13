package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.Passenger
import akka.actor.testkit.typed.scaladsl.ActorTestKit

/**
  * Partly covers FR2: replies that a queried passenger is blacklisted or is not blacklisted.
  */
object PassengerBlacklistActorSpec:
    def main(args: Array[String]): Unit =
        val testKit = ActorTestKit()
        try
            repliesWhetherPassengerIsBlacklisted(testKit)
            println("PassengerBlacklistActorSpec: 2 checks passed")
        finally
            testKit.shutdownTestKit()

    private def repliesWhetherPassengerIsBlacklisted(testKit: ActorTestKit): Unit =
        val blacklistedPassenger = Passenger(1)
        val otherPassenger = Passenger(2)
        val blacklist = testKit.spawn(PassengerBlacklistActor(Set(blacklistedPassenger)))
        val dispatcher = testKit.createTestProbe[DispatcherActor.DispatcherCommand]()

        blacklist ! PassengerBlacklistActor.QueryBlacklist(blacklistedPassenger, dispatcher.ref)
        dispatcher.expectMessage(DispatcherActor.BlacklistReply(blacklistedPassenger, isBlacklisted = true))

        blacklist ! PassengerBlacklistActor.QueryBlacklist(otherPassenger, dispatcher.ref)
        dispatcher.expectMessage(DispatcherActor.BlacklistReply(otherPassenger, isBlacklisted = false))
