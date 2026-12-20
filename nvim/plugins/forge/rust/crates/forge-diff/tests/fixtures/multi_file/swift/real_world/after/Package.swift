// swift-tools-version: 5.10

import PackageDescription

let package = Package(
    name: "TrailNotebook",
    platforms: [.macOS(.v13)],
    products: [
        .library(name: "TrailLog", targets: ["TrailLog"]),
        .executable(name: "trail-log", targets: ["TrailDemo"]),
    ],
    targets: [
        .target(name: "TrailLog"),
        .executableTarget(
            name: "TrailDemo",
            dependencies: ["TrailLog"]
        ),
    ]
)
