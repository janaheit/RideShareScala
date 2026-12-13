# Uber simulation

This project implements a ride sharing platform for the Software architectures course using Akka Actor Systems.

## Testing
Since the build.sbt does not include a standard testing framework, run each test suite manually from the project root:

```sh
sbt 'Test / runMain Assignment2_Actors.actors.BankActorSpec'
sbt 'Test / runMain Assignment2_Actors.actors.PassengerActorSpec'
sbt 'Test / runMain Assignment2_Actors.actors.PricingServiceActorSpec'
sbt 'Test / runMain Assignment2_Actors.actors.DriverActorSpec'
sbt 'Test / runMain Assignment2_Actors.actors.PassengerBlacklistActorSpec'
sbt 'Test / runMain Assignment2_Actors.actors.RideMonitorActorSpec'
sbt 'Test / runMain Assignment2_Actors.actors.DispatcherActorSpec'
```
