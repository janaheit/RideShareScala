package Assignment2_Actors.domain_objects

enum DriverAvailability:
    case Reserved, Available, OnRide

final case class DriverId(value: Int)

// This is the domain object that represents a driver. It keeps the logic and state transitions out of 
// the actor framework and makes unit testing easier.
final case class Driver(id: DriverId, availability: DriverAvailability, location: Location):

    def moveTo(newLocation: Location): Either[String, Driver] =
        Right(copy(location = newLocation))

    def acceptRide(): Either[String, Driver] =
        if (availability == DriverAvailability.Reserved) then 
            Right(copy(availability = DriverAvailability.OnRide))
        else
            Left(s"The driver $id is reserved or busy, so they cannot accept the ride")

    def reserveDriver(): Either[String, Driver] =
        if (availability == DriverAvailability.Available) then 
            Right(copy(availability = DriverAvailability.Reserved))
        else
            Left(s"The driver $id is not available to be reserved")

    def rejectRide(): Either[String, Driver] =
        if (availability == DriverAvailability.Reserved) then 
            Right(copy(availability = DriverAvailability.Available))
        else
            Left(s"The driver $id is not reserved, so there is nothing to reject")

    def completeRide(): Either[String, Driver] =
        if (availability == DriverAvailability.OnRide) then 
            Right(copy(availability = DriverAvailability.Available))
        else
            Left(s"The driver ${id} was not riding, so ride cannot be completed")
     
