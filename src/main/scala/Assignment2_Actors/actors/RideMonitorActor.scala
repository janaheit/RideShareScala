package Assignment2_Actors.actors

import Assignment2_Actors.domain_objects.*
import akka.actor.typed.Behavior
import akka.actor.typed.scaladsl.Behaviors

/**
  * The RideMonitorActor monitors all completed rides: when a ride completes, it receives a message and 
  * stores the ride in its domain object. Upon request, the RideMonitorActor can also reply to LogRequests 
  * (total rides and total sales)
  */
object RideMonitorActor: 

    sealed trait MonitorCommand

    final case class RideCompleted(
        ride: Ride, 
        cost: Double, 
        paid: Boolean
    ) extends MonitorCommand

    final case class LogTotalRides() extends MonitorCommand
    final case class LogTotalSales() extends MonitorCommand

    def apply(): Behavior[MonitorCommand] = 
        val initialState = RideMonitor(Set.empty)
        monitor(initialState)

    def monitor(state: RideMonitor): Behavior[MonitorCommand] = 
        Behaviors.receive { (context, command) => 
            command match
                case RideCompleted(ride, cost, paid) => 
                    state.addRide(ride, cost, paid) match 
                        case Left(reason) => 
                            context.log.error("Something went wrong with ride completion: {}", reason)
                            Behaviors.same
                        case Right(updatedState) => 
                            context.log.info("Ride {} was completed and successfully added to monitoring", ride.id)
                            monitor(updatedState)   
                case LogTotalRides() => 
                    context.log.info("The total rides that were completed are {}", state.countTotal())
                    Behaviors.same
                case LogTotalSales() => 
                    context.log.info("The total sales made were {} euros", state.countTotalSales())
                    Behaviors.same       
        }