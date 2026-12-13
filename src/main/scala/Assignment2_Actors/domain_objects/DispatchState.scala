package Assignment2_Actors.domain_objects

final case class DispatchState(
    drivers: List[Driver], 
    nextRideId: Int,
    rejectedDriversForRide: Map[RideId, List[DriverId]],
    pendingRequests: Map[Passenger, Ride]
):

    def createRide(passenger: Passenger, pickup: Location, dropoff: Location): Either[String, (Ride, DispatchState)] =
        if pendingRequests.contains(passenger) then Left(s"Passenger $passenger.id already has a requested ride")
        else 
            val ride = Ride(RideId(nextRideId), passenger=passenger, driver=None, pickup = pickup, dropoff = dropoff)
            // update state: new ride id and pending request added
            Right(ride, copy(nextRideId=nextRideId+1, pendingRequests = pendingRequests.updated(passenger, ride)))

    def getPendingRequestFor(passenger: Passenger): Either[String, Ride] = 
        pendingRequests.get(passenger) match
            case Some(ride) => 
                Right(ride)
            case None => 
                Left(s"No ride pending for this passenger $passenger")
    

    /**
      * @param rideId
      * @return all drivers that are available, except if they already rejected this ride once
      */
    private def availableDrivers(rideId: RideId): List[Driver] =
        drivers
        .filter(driver => driver.availability == DriverAvailability.Available)
        .filter(driver => rejectedDriversForRide.get(rideId) match 
                                case Some(driverIds) => !driverIds.contains(driver.id)
                                case None => true)

    /**
      * Finds the closest available driver. Drivers who have previously rejected this ride are not 
      * taken into account. If multiple drivers are the same distance away, the driver with the lower
      * id will be assigned.
      *
      * @param ride
      * @return the closest driver to this ride's pickup point
      */
    def reserveClosestDriver(ride: Ride): Either[String, (Ride, DispatchState)] = 
        val closest = availableDrivers(ride.id)
            .map(driver => (driver, driver.location.distanceTo(ride.pickup)))
            // sorts by distance and if tied, by driver id
            .minByOption((driver, distance) => (distance, driver.id.value))

        closest match
            case Some(driver, distance) => 
                driver.reserveDriver() match 
                    case Left(reason) => Left("Driver could not be reserved")
                    case Right(driver) => 
                        val updatedRide = ride.copy(driver=Some(driver))
                        Right(
                            updatedRide, 
                            copy(
                                drivers= drivers.map(d => if d.id == driver.id then driver else d),
                                pendingRequests = pendingRequests.updated(updatedRide.passenger, updatedRide)
                                ))
            case None => Left("No driver available")

    def markPassengerAvailable(passenger: Passenger): DispatchState =
        removePendingRideForPassenger(passenger)

    def removePendingRideForPassenger(passenger: Passenger): DispatchState = 
        copy(pendingRequests=pendingRequests.removed(passenger))

    def endRide(ride: Ride): Either[String, DispatchState] = 
        ride.driver.get.completeRide() match
            case Left(reason) => 
                Left(s"Could not complete ride, because $reason")
            case Right(updatedDriver) => 
                Right(copy(pendingRequests=pendingRequests.removed(ride.passenger), drivers = drivers.map(driver => if driver.id == ride.driver.get.id then updatedDriver else driver)))

    def acceptRideForDriver(driverId: DriverId): DispatchState = 
        copy(drivers = drivers.map(driver => if driver.id == driverId then driver.copy(availability = DriverAvailability.OnRide) else driver))

    def startRideOfPassengerWithDriver(passenger: Passenger, driverId: DriverId): Either[String, DispatchState] = 
        // update driver state
        drivers.find(driver => driver.id == driverId) match
            case None =>
                Left(s"No driver found with the id $driverId")
            case Some(updatedDriver) => 
                val updatedDrivers = drivers.map(driver => if driver.id == driverId then driver.copy(availability = DriverAvailability.OnRide) else driver)
                // update ride state
                getPendingRequestFor(passenger) match
                    case Left(reason) => Left(s"No pending request for $passenger")
                    case Right(fetchedRide) =>
                        fetchedRide.activateRide(updatedDriver) match
                            case Left(reason) => Left(reason)
                            case Right(updatedRide) => Right(copy(drivers = updatedDrivers, pendingRequests = pendingRequests.updated(passenger, updatedRide)))
                    

    def rejectRideForDriver(ride: Ride): Either[String, DispatchState] =
        val driverId = ride.driver.get.id
        val updatedRejectedDrivers = rejectedDriversForRide.updated(
            ride.id,
            rejectedDriversForRide.getOrElse(ride.id, List.empty) :+ driverId
        )
      
        pendingRequests.get(ride.passenger) match
            case Some(currentRide) 
                if currentRide.id == ride.id && currentRide.driver.exists(_.id == driverId) => 
                    // remove driver from pending requests
                    val updatedPendingRequests = pendingRequests.updated(ride.passenger, currentRide.copy(driver=None))

                    drivers.find(_.id == driverId) match
                        case Some(driver) =>
                            driver.rejectRide().map { updatedDriver =>
                                copy(
                                    pendingRequests = updatedPendingRequests,
                                    rejectedDriversForRide = updatedRejectedDrivers,
                                    drivers = drivers.map(d =>
                                        if d.id == driverId then updatedDriver else d
                                    )
                                )
                            }
                        case None =>
                            Left(s"No driver found in the registry with id $driverId")
            case None => 
                Left("ride for passenger does not exist")
            case _ =>
                Left(s"ride $ride.id no longer matches with state")
            