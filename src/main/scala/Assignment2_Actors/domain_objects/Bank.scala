package Assignment2_Actors.domain_objects

final case class Bank(
    accounts: Map[AccountId, Account],
    chargedRides: Set[RideId]
):

    def payRide(rideId: RideId, from: AccountId, to: AccountId, amount: Double): Either[String, Bank] =
        if chargedRides.contains(rideId) then
            Left(s"Ride $rideId was already paid")
        else 
            // with this syntax for and yield will internally short circuit if any of the for clauses
            // return Left and will also return left
            // otherwise yield will use the right values
            // NOTE: use <- and not = 
            for
                payer           <- accounts.get(from).toRight(s"Unknown payer id $from")
                receiver        <- accounts.get(to).toRight(s"Unknown receiver id $to")
                nextPayer       <- payer.withdraw(amount)
                nextReceiver    <- receiver.deposit(amount)
            yield copy(
                accounts = accounts.updated(from, nextPayer).updated(to, nextReceiver),
                chargedRides = chargedRides.+(rideId)
            )