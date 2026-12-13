# Little Worlds

An attempt at a small, declarative framework for modeling interactive worlds. Written in Haskell.

The core idea is that world descriptions and states—including the general state of the world and the mental states of its inhabitants—are immutable. Player and NPC actions are modeled as side-effect-free state transitions.

In the future, some transitions may be non-deterministic or delegated to AI agents. These agents may inhabit and explore the world, learn about it (including other characters' roles and intentions), and act independently to pursue their goals, while remaining subject to the rules of the world.

The project currently includes a simple text-adventure prototype, but the underlying model is intended to be independent of its presentation, allowing for other front-ends in the future.
