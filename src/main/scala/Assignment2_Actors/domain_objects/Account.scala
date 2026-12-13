package Assignment2_Actors.domain_objects

enum AccountId: 
    case PassengerAccount(passengerId: Passenger)
    case DriverAccount(driverId: DriverId)

final case class Account(
    accountId: AccountId,
    balance: Double
):

    def withdraw(amountToWithdraw: Double): Either[String, Account] =
        if amountToWithdraw < 0 then 
            Left(s"Amount to withdraw must not be negative")
        else if amountToWithdraw > balance then 
            Left(s"Could not withdraw, not enough money")
        else Right(copy(balance=balance-amountToWithdraw))

    def deposit(amountToDeposit: Double): Either[String, Account] =
        if amountToDeposit < 0 then
            Left(s"Amount to deposit must not be negative")
        else Right(copy(balance=balance+amountToDeposit))
