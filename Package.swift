// swift-tools-version: 6.0

import PackageDescription

let package = Package(
    name: "SCMUtilsBundle",
    platforms: [
        .iOS(.v17),
        .macOS(.v14),
        .visionOS(.v1)
    ],
    products: [
        .library(
            name: "SCMUtilsBundleSupport",
            targets: ["SCMUtilsBundleSupport"]
        )
    ],
    targets: [
        .target(
            name: "SCMUtilsBundleSupport",
            path: ".",
            exclude: [
                ".git",
                ".gitignore",
                "LICENSE",
                "Package.swift",
                "README.md"
            ],
            sources: [
                "Sources/SCMUtilsBundleSupport"
            ],
            resources: [
                .copy("Bootstrap"),
                .copy("LispKit"),
                .copy("Overlays"),
                .copy("Upstream"),
                .copy("scripts")
            ]
        )
    ]
)

