# RTL simulator architecture

[Simulation](simulation/simulation.hpp) represents one simulation run. [main.cpp](main.cpp) parses the command line into [SimConfig](simulation/config.hpp), constructs a `Simulation` and returns the result of `run()`.

## Components

`Simulation` owns the following components. It coordinates their lifetimes and decides when to advance, stop and finish the run.

| Component | Responsibility |
| --- | --- |
| [Models](model/models.hpp) | Owns and connects the hardware models. A model implements hardware behavior in C++. RTL can replace it by providing the same behavior at its interface. |
| [Services](service/services.hpp) | Manages optional tools that support the simulation. With all services disabled, the simulator must still run normally and the simulated hardware must behave the same way. |
| [DPIContext](dpi_c/context.hpp) | Binds RTL callbacks to the models for this run and records callback failures. The [DPI-C adapters](dpi_c/) translate between RTL signals and C++ requests and results. |
| [Platform](platform/platform.hpp) | Encapsulates the simulation engine. It implements reset, clock evaluation and finalization, and reports completion and errors. |

## How the components interact

[Simulation::run()](simulation/simulation.cpp) resets the platform and advances it one cycle at a time. During evaluation, RTL can call the models through DPI-C. At cycle boundaries, `Simulation` checks platform and DPI status and coordinates work with `Services`.

`Simulation` runs RTL final blocks before deciding the outcome and shutting down services. The models and DPI context outlive the platform so callbacks remain valid through teardown.

For setup and build instructions, see the [quick start](../README.md#quick-start).
