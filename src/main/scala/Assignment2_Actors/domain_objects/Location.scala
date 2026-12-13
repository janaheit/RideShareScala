package Assignment2_Actors.domain_objects

final case class Location(x: Double, y: Double):

    def distanceTo(otherLocation: Location): Double = 
        math.sqrt(math.pow(otherLocation.x - x, 2) + math.pow(otherLocation.y - y, 2))
