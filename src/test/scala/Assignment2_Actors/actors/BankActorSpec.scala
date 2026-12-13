package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.*
import akka.actor.testkit.typed.scaladsl.ActorTestKit

/**
  * Covers FR8: rejects a fare exceeding available funds, accepts a fare within the balance, and rejects
  * a duplicate charge for the same ride.
  */
object BankActorSpec:
    def main(args: Array[String]): Unit =
        val testKit = ActorTestKit()
        try
            insufficientPaymentDoesNotConsumeFunds(testKit)
            successfulRideIsChargedOnlyOnce(testKit)
            println("BankActorSpec: 2 tests passed")
        finally
            testKit.shutdownTestKit()

    private def initialAccounts(passenger: Passenger, driver: DriverId, passengerBalance: Double, driverBalance: Double): Map[AccountId, Account] =
        Map(
            AccountId.PassengerAccount(passenger) -> Account(AccountId.PassengerAccount(passenger), passengerBalance),
            AccountId.DriverAccount(driver) -> Account(AccountId.DriverAccount(driver), driverBalance)
        )

    private def insufficientPaymentDoesNotConsumeFunds(testKit: ActorTestKit): Unit =
        val passenger = Passenger(1)
        val driver = DriverId(1)
        val bank = testKit.spawn(BankActor(initialAccounts(passenger, driver, 25.0, 0.0)))
        val replies = testKit.createTestProbe[DispatcherActor.DispatcherCommand]()
        val rideId = RideId(1)

        bank ! BankActor.PaymentRequested(passenger, driver, rideId, 26.0, replies.ref)
        replies.expectMessage(DispatcherActor.PaymentReply(passenger, 26.0, paid = false))

        bank ! BankActor.PaymentRequested(passenger, driver, rideId, 25.0, replies.ref)
        replies.expectMessage(DispatcherActor.PaymentReply(passenger, 25.0, paid = true))

    private def successfulRideIsChargedOnlyOnce(testKit: ActorTestKit): Unit =
        val passenger = Passenger(2)
        val driver = DriverId(2)
        val bank = testKit.spawn(BankActor(initialAccounts(passenger, driver, 50.0, 0.0)))
        val replies = testKit.createTestProbe[DispatcherActor.DispatcherCommand]()
        val rideId = RideId(2)

        bank ! BankActor.PaymentRequested(passenger, driver, rideId, 30.0, replies.ref)
        replies.expectMessage(DispatcherActor.PaymentReply(passenger, 30.0, paid = true))

        bank ! BankActor.PaymentRequested(passenger, driver, rideId, 30.0, replies.ref)
        replies.expectMessage(DispatcherActor.PaymentReply(passenger, 30.0, paid = false))

        bank ! BankActor.PaymentRequested(passenger, driver, RideId(3), 21.0, replies.ref)
        replies.expectMessage(DispatcherActor.PaymentReply(passenger, 21.0, paid = false))

        bank ! BankActor.PaymentRequested(passenger, driver, RideId(4), 20.0, replies.ref)
        replies.expectMessage(DispatcherActor.PaymentReply(passenger, 20.0, paid = true))
