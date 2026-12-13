package Assignment2_Actors.domain_objects

enum RideState:
    case Requested, Active, Cancelled, Completed

final case class RideId(value: Int)

final case class Ride(
    id: RideId, 
    state: RideState = RideState.Requested, 
    passenger: Passenger, 
    driver: Option[Driver] = None,
    pickup: Location, 
    dropoff: Location
    ):
    
    def activateRide(driver: Driver): Either[String, Ride] = 
        state match
            // NOTE => for match and case 
            case RideState.Requested => 
                Right(copy(state = RideState.Active, driver=Some(driver.copy(availability = DriverAvailability.OnRide))))
            case _ => Left(s"Ride $id cannot be activated, because it was not Requested before. State was: $state")
    
    def cancelRide():  Either[String, Ride] = 
        state match
            case RideState.Requested => Right(copy(state = RideState.Cancelled, driver=None))
            case _ => Left(s"Ride $id cannot be cancelled, because it was not Requested before. State was: $state")
    
    def completeRide(): Either[String, Ride] = 
        state match
            case RideState.Active => Right(copy(state = RideState.Completed))
            case _ => Left(s"Ride $id cannot be completed, because it was not Active before. State was: $state")

    def distance(): Double =
        pickup.distanceTo(dropoff)
    
