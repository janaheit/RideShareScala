package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.*
import akka.actor.testkit.typed.scaladsl.ActorTestKit

/**
  * Partly covers FR2: forwards a passenger's pickup and drop-off locations as a ride request to the Dispatcher.
  *
  * Note: Rejection and completion notifications, and the passenger's ability to request again after
  * completion, are not verified here, since they depend on the DispatchActor.
  */
object PassengerActorSpec:
    def main(args: Array[String]): Unit =
        val testKit = ActorTestKit()
        try
            requestRideSendsRequestToDispatcher(testKit)
            println("PassengerActorSpec: 1 test passed")
        finally
            testKit.shutdownTestKit()

    private def requestRideSendsRequestToDispatcher(testKit: ActorTestKit): Unit =
        val passenger = Passenger(1)
        val pickup = Location(1.0, 2.0)
        val dropoff = Location(5.0, 8.0)
        val passengerActor = testKit.spawn(PassengerActor(passenger))
        val dispatcher = testKit.createTestProbe[DispatcherActor.DispatcherCommand]()

        passengerActor ! PassengerActor.RequestRide(pickup, dropoff, dispatcher.ref)

        dispatcher.expectMessage(DispatcherActor.RideRequested(passenger, pickup, dropoff, passengerActor))
