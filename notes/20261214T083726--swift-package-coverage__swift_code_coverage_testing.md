---
title:      Swift Package Coverage
date:       2026-12-14T08:37:26+01:00
tags:       swift, code, coverage, testing
identifier:
signature:
---

For a Swift package, create an Xcode demo/test application inside the Swift package repo directory. Layout should be:

```
MyPackage/
  Package.swift
  DemoApp/
    DemoApp/
      ContentView.swift
      DemoApp.swift
    DemoApp.xcodeproj
    DemoAppUITests/
    DemoAppTests/
  Sources/
    MyPackage/
    ...
  Tests/
    MyPackageTests/
    ...
```

Open `DemoApp.xcodeproj` in  Xcode.

1. Choose "Manage Schemes "
2. Select the package scheme (eg. `MyPackage`)
3. Change to "Container" to be the demo/test app (eg. `DemoApp project`) instead of the package name
4. Make sure the project scheme is selected and press "Edit "

In the scheme editor, click on "Test" in the sidebar. There should be an existing test plan with the name of the package
and "(Autocreated)" appended after it. Click the circle with the arrow ⮊ to edit it.

1. Save the test plan when asked.
2. The default location should be the demo/test app project root, at the same level as the Xcode project file.
3. Click on "Choose Targets " at the upper-right of the plan.
4. Select the demo app test target (eg. `DemoAppUITests`)

Click on the "Configurations" tab at the top of the test plan window.

1. Select `Shared Settings`
2. Change **Code Coverage** from `Off` to `On`
3. Consider changing **Test Repetition Mode** to `Retry on Failure` if using Github actions
4. Under _UI testing_, disable **Automatic Screen Capture**

Try doing an `xcodebuild test ` and verify with `xccov` that the coverage stats match what Xcode reports out. Example from
one of my packages (HelpInfoSpotlightOverlay):

```
xcrun xccov view --report --only-targets TestResults.xcresult
ID Name                                          # Source Files Coverage
-- --------------------------------------------- -------------- -----------------
0  HelpInfoSpotlightOverlay                      12             93.95% (714/760)
1  HelpInfoSpotlightOverlayDemo                  2              67.33% (639/949)
2  HelpInfoSpotlightOverlayTestApp.app           2              100.00% (23/23)
3  HelpInfoSpotlightOverlayTestAppUITests.xctest 1              96.89% (374/386)
4  SnapshotTesting                               28             11.05% (656/5935)
```
