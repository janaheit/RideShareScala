# Uber simulation

This project implements a ride sharing platform for the Software architectures course using Akka Actor Systems.

## Testing
Since the build.sbt does not include a standard testing framework, run the tests manually from the project root:

```sh
sbt 'Test / runMain Assignment2_Actors.actors.BankActorSpec' \
    'Test / runMain Assignment2_Actors.actors.PassengerActorSpec' \
    'Test / runMain Assignment2_Actors.actors.PricingServiceActorSpec' \
    'Test / runMain Assignment2_Actors.actors.DriverActorSpec' \
    'Test / runMain Assignment2_Actors.actors.PassengerBlacklistActorSpec' \
    'Test / runMain Assignment2_Actors.actors.RideMonitorActorSpec' \
    'Test / runMain Assignment2_Actors.actors.DispatcherActorSpec' \
```
