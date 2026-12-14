# ROS 2 Jazzy

The channel packages ROS 2 Jazzy Jalisco in
`(systole packages ros2 jazzy)`.  Each ROS package `foo_bar` is the Guix
package `ros-foo-bar-jazzy`, at the version the Jazzy rosdistro
releases.

## Installing

`ros-jazzy` gathers the `ros_core` and `ros_base` variants of
[ros2/variants](https://github.com/ros2/variants) into one profile entry:

```sh
guix shell ros-jazzy
```

Not packaged, on purpose:

- Fast DDS and its typesupports: Eclipse Cyclone DDS is the middleware.
- RTI Connext (proprietary) and iceoryx (Cyclone DDS's optional
  shared-memory transport).
- The Rust generator (`rosidl_generator_rs`).
- The `gtest_vendor`/`gmock_vendor` shims: Guix's googletest is used.
- The pure meta-packages (`ros_core`, `ros_base`, `geometry2`, ...),
  whose role `ros-jazzy` plays.

The `desktop` variant (rviz2, rqt, demos) and Gazebo are not packaged.

## Environment

A ROS installation is normally activated by sourcing a workspace's
`setup.bash`, which runs the ament environment hooks of every package.
A Guix profile does not do that: its environment comes only from the
*search paths* of its packages, and a search path's value is always a
list of directories or files of the profile, never a fixed string (see
`evaluate-search-paths` in `guix/search-paths.scm` and `build-etc/profile`
in `guix/build/profiles.scm`).

So `ros-jazzy` sets the path variables (`AMENT_PREFIX_PATH`,
`CMAKE_PREFIX_PATH`, `ROS_PACKAGE_PATH`, `PYTHONPATH`, `LD_LIBRARY_PATH`)
like any Guix package, and the fixed values are handled as follows:

- **`ROS_DISTRO`, `ROS_VERSION`, `ROS_PYTHON_VERSION`**, which
  `ros_environment`'s hooks would set, are set by the `ros2` command
  itself (a wrapper in `ros-ros2cli-jazzy`) for every `ros2`
  subcommand.  Programs started outside `ros2` that read them need
  them exported:

  ```sh
  export ROS_DISTRO=jazzy ROS_VERSION=2 ROS_PYTHON_VERSION=3
  ```

- **`RMW_IMPLEMENTATION`** selects the middleware for every ROS
  process, not only `ros2`; set it to Cyclone DDS:

  ```sh
  export RMW_IMPLEMENTATION=rmw_cyclonedds_cpp
  ```

To set these for a user or a whole machine, use the configuration that
does hold fixed values: `home-environment-variables-service-type` in
Guix Home, or `session-environment-service-type` in an operating system:

```scheme
(simple-service 'ros-environment home-environment-variables-service-type
                '(("ROS_DISTRO" . "jazzy")
                  ("ROS_VERSION" . "2")
                  ("ROS_PYTHON_VERSION" . "3")
                  ("RMW_IMPLEMENTATION" . "rmw_cyclonedds_cpp")))
```

## Discovery

Cyclone DDS discovers other nodes by multicast on the local subnet.  On
a machine with several interfaces (Wi-Fi, Ethernet, a VPN such as
Tailscale) that may find no working path: nodes do not see each other,
`ros2 topic list` returns nothing, and some commands hang when exiting.
For nodes on the same machine, keep discovery on the loopback interface:

```sh
export ROS_AUTOMATIC_DISCOVERY_RANGE=LOCALHOST
```

`ros2` commands share a background daemon.  One started while discovery
was not working stays that way and makes later `ros2` commands hang,
even with the setting above; stop it with `ros2 daemon stop`.

## Logging and bags

- `rcl` logs through spdlog, Jazzy's default: node log messages also go
  to files under `~/.ros/log` (or `ROS_LOG_DIR`).
- `ros2 bag record` writes MCAP files by default; SQLite 3 is available
  with `-s sqlite3`.
