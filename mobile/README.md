# Leksah on iOS and Android

These are remote clients: small native apps that open the leksah running on
your Mac (or Linux machine) over the network. leksah's UI is a web page that
leksah serves itself, so each app is a full-screen web view pointed at it.
Nothing of the IDE runs on the phone. Builds, terminals, language servers and
agents all stay on the computer.

| directory | what is there |
|---|---|
| `ios/` | A SwiftUI app with a `WKWebView`, an xcodegen spec, and `build.sh`. |
| `android/` | A Kotlin app with a `WebView`, a Gradle project, `shell.nix` for the SDK, and `build.sh`. |

## Turning on remote access

By default leksah's UI server listens on the loopback interface only, so
nothing else on the network can reach it. To let the apps in, run this on the
computer running leksah:

```
leksah-cmd remote enable
leksah-cmd restart
```

`enable` writes a random token to `~/.leksah-0.17/remote-access-token`
(readable by you only) and prints pairing URLs such as:

```
http://my-mac.local:3367/?leksah-token=…
http://192.168.1.20:3367/?leksah-token=…
```

The restart makes leksah listen on every interface. From then on, a request
from another machine is refused unless it carries the token.

- **The pairing step:** the first request carries the token in the URL. leksah
  answers with a redirect that sets an HttpOnly cookie.
- **Later requests:** the cookie is checked on every request, including the
  websocket.
- **Turning it off:** `leksah-cmd remote disable` deletes the token. Remote
  clients are refused at once, and after a restart leksah listens on loopback
  only again.

`leksah-cmd remote url` prints the URLs again, and `leksah-cmd remote status`
says whether remote access is on.

The connection is plain HTTP, so anyone who can watch the network between the
phone and the computer can see the token. Use remote access on a network you
trust.

## Pairing a phone

Open the app and paste one of the pairing URLs into it. On an iPhone,
Universal Clipboard carries a URL copied on the Mac to the phone. The `.local`
name keeps working when the computer's address changes. The phone must be on
the same network as the computer.

- **Where the URL is kept:** the iOS app keeps it in the Keychain, the Android
  app in its private preferences.
- **Each launch:** the app opens the URL, and leksah sets the cookie again.
- **The menu:** a three-finger tap brings up a menu to reload the page or
  change the server.

On first launch, iOS asks for permission to find devices on the local
network. Allow it, or the app cannot reach the Mac.

## iOS

Requirements:
- **Xcode:** the system Xcode in `/Applications`.
- **An Apple developer team:** used for automatic signing.
- **nix:** for xcodegen.

To build:

```
cd mobile/ios
LEKSAH_IOS_TEAM=ABCDE12345 ./build.sh             # build
LEKSAH_IOS_TEAM=ABCDE12345 ./build.sh --install   # build, install on the connected iPhone, launch
```

Optional variables:
- **`LEKSAH_IOS_BUNDLE_ID`:** the bundle id (default `org.leksah.remote`). A
  bundle id belongs to one team, so you may need your own.
- **`LEKSAH_PAIRING_URL`:** builds a pairing URL into the app, so it connects
  without asking. The token is then inside the app bundle, so keep such builds
  to your own devices.
- **`DEVICE`:** the device to install on, when more than one is connected.
  Give it after `--install`, as a name or an identifier from
  `xcrun devicectl list devices`.

`build.sh` generates `Leksah.xcodeproj` from `project.yml`. The project is not
committed. You can open it in Xcode after a build.

## Android

Requirement: nix. `shell.nix` provides the Android SDK (platform and
build-tools 35), JDK 17 and Gradle from the nixpkgs that leksah's
`flake.lock` pins. Using it accepts the Android SDK license.

```
cd mobile/android
./build.sh             # app/build/outputs/apk/debug/app-debug.apk
./build.sh --install   # and adb install it
```

The first build downloads the Android Gradle plugin from Google's Maven.
`minSdk` is 26 (Android 8), so the adaptive launcher icon is used everywhere.

## Icons

Both apps' icons come from `leksah/osx/leksah-macapp.icns`:
- **iOS:** a full-bleed 1024×1024 PNG (`ios/Leksah/Assets.xcassets`). iOS
  rounds the corners itself.
- **Android:** an adaptive icon background (108dp, the glyph inside the safe
  zone), plus legacy mipmaps.

## Limits

- **Layout:** leksah's UI is laid out for a desktop. It is usable on a phone in
  landscape, and better on an iPad. A phone layout is future work.
- **Handoff:** with `LEKSAH_HANDOFF=1`, the successor instance serves on an
  ephemeral loopback port. Remote clients reach leksah only through the fixed
  port, after a normal restart.
