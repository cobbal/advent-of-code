// swift-tools-version: 5.10

import PackageDescription

let package = Package(
    name: "advent-of-code-2026",
    targets: [
        .executableTarget(
            name: "main",
            path: ".",
            exclude: [
                "justfile",
                "shell.nix",
            ],
        ),
    ]
)
