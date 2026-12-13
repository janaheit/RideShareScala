package Assignment2_Actors.domain_objects

/**
  * Location in this project is simply implemented using 2D coordinates on a grid.
  * The unit of x and y is meters.
  */
final case class Location(x: Double, y: Double):

    /**
      * Calculates distance from itself to another location. 
      * Uses the Euclidian distance calculation based on 2D points on a Cartesian grid.
      * @param otherLocation
      * @return distance in meters
      */
    def distanceTo(otherLocation: Location): Double = 
        math.sqrt(math.pow(otherLocation.x - x, 2) + math.pow(otherLocation.y - y, 2))
