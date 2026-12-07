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

leksah's UI server is plain HTTP on the loopback interface, and nothing else
on the network can reach it. On the computer running leksah, run:

```
leksah-cmd remote enable
leksah-cmd restart
```

`enable` makes two secrets and a certificate:
- **a random token** and **the certificate's private key:** on macOS in the
  login Keychain (service `org.leksah.remote-access`), elsewhere in
  `~/.leksah-0.17/`, readable by you only. They go into the Keychain through
  `security`'s stdin, so they never appear on a command line, and the key is
  never written to disk. Files from an older leksah are moved into the
  Keychain the first time they are read.
- **a self-signed certificate,** in `~/.leksah-0.17/remote-tls/cert.pem`.
- **`~/.leksah-0.17/remote-access-on`:** an empty file that says remote access
  is on. leksah checks it on every request.

It then prints pairing URLs such as:

```
https://my-mac.local:4367/?leksah-token=…&leksah-cert=…
https://192.168.1.20:4367/?leksah-token=…&leksah-cert=…
```

After the restart, leksah also listens for HTTPS on every interface. The port
is leksah's own plus 1000, so 4367 for the default 3367.

Every request on the HTTPS port must carry the token:
- **Pairing:** the first request carries it in the URL. leksah answers with a
  redirect that sets a cookie that is Secure, HttpOnly and SameSite=Strict.
- **Later requests:** the cookie is checked on every request, the websocket
  included.

The certificate is pinned:
- **`leksah-cert`** is the SHA-256 fingerprint of leksah's certificate.
- **Each app** accepts that certificate and no other for the server. The
  connection is encrypted, and the phone knows it is talking to your leksah,
  even on a network you don't trust.
- **Browsers** don't know the fingerprint. One on another machine would warn
  about the certificate, so use the apps.

Other commands:
- **`leksah-cmd remote url`:** prints the URLs again. They carry the shared
  token, which any number of devices can use.
- **`leksah-cmd remote status`:** says whether remote access is on, and how
  many phones are paired with a code.
- **`leksah-cmd remote devices`:** lists the phones paired with a code: an
  id, when, what kind of device, and from which address.
- **`leksah-cmd remote revoke ID`:** turns that one phone away. Its requests
  are refused at once, and a running leksah closes its open connections.
  The other phones carry on.
- **`leksah-cmd remote stats`:** what each connected page is costing:
  round trips by the code that made them and how long they took, blocking
  requests, ping times (see "The connection is kept light" below).
- **`leksah-cmd remote disable`:** deletes the token and forgets the paired
  phones. Remote clients are refused at once, and after a restart the HTTPS
  port closes.
- **`leksah-cmd remote reset`:** makes a new token and certificate, and
  forgets the paired phones. Every phone is turned away until it pairs
  again. Restart leksah too: a running leksah serves the certificate it
  started with, and its QR code names that one until it restarts.

The loopback port has its own checks. Being on the same machine is not enough,
because a web page open in a local browser can make the browser send requests
to `127.0.0.1`. So leksah also refuses:
- a `Host` that isn't a loopback name (DNS rebinding);
- an `Origin` that isn't leksah's own (another site opening its websocket).

## Pairing a phone

In leksah on the Mac, choose **Workspace ▸ Pair a Phone…**. Then either:
- **The phone's camera:** point it at the code and open the link in Leksah
  (on an iPhone, tap **Open in Leksah**);
- **In the app:** tap **Scan QR Code**. On Android this is Google's code
  scanner from Play services: the app needs no camera permission, and gets
  only the code's text.

The QR code doesn't hold leksah's key. It holds a **one-time pairing code**:
- **Trading it:** the app sends the code to
  `https://HOST:4367/leksah-pair`, over a connection pinned to the
  certificate fingerprint that is also in the QR code. leksah answers with
  a token made for this phone alone, and the app keeps it in the Keychain.
  leksah keeps only the token's SHA-256, in `~/.leksah-0.17/remote-devices`,
  so `leksah-cmd remote revoke` can turn this phone away and no other. (A
  phone paired before leksah gave each its own token keeps working with the
  shared one; pair it again to give it its own.)
- **Once only:** a code works once. It stops working when the dialog closes,
  after two minutes at most. A photo of the code, or a copy kept by another
  app, is useless after that.
- **Not a web link:** the code's scheme is `org.leksah.remote:`, so the
  Camera app offers it to the Leksah app and never opens it in Safari.
  Nothing is sent in the clear: the app turns it into an `https` request.
- **Asked first:** any app or web page can open an `org.leksah.remote:`
  link, not just the camera. So a link from outside the app that names a
  different leksah (another certificate) is only used after you tap
  **Pair** in the app. A planted link can't quietly move the phone to
  someone else's server.

Whoever scans the code first, within those two minutes, gets into leksah,
terminals included. So the dialog is careful too:
- **A warning first:** the dialog explains the risk, and shows the code only
  after you tick "Nobody else can see my screen".
- **Never stored:** the code is drawn in memory as an inline SVG. It is never a
  file or on the clipboard, it can't be dragged or saved with a long press,
  and its text isn't shown.
- **Revoked on close:** closing the dialog, or the window it is in, revokes
  the code, used or not.
- **If a phone is lost:** `leksah-cmd remote devices`, then
  `leksah-cmd remote revoke ID`.
- **If the key leaks:** `leksah-cmd remote reset` makes a new key and unpairs
  every phone.

If the computer has several addresses, the dialog lets you choose: the
`.local` name follows the Mac when its address changes, and an IP address
works where mDNS doesn't.

You can paste the URL instead:
1. Copy it on the Mac: `leksah-cmd remote url | head -1 | pbcopy`.
2. In the app, tap **Paste**, then **Connect**. On an iPhone, Universal
   Clipboard carries the URL across.

The `.local` name keeps working when the computer's address changes. The
phone must be on the same network as the computer.

- **Where the URL is kept:** the iOS app keeps it in the Keychain (this device
  only), the Android app in its private preferences. Neither goes into a
  backup or moves to a new phone; a new phone pairs again.
- **Each launch:** the app opens the URL, and leksah sets the cookie again.
- **The menu:** a three-finger tap brings up a menu to reload the page or
  change the server.
- **Narrow mode:** the apps add `LeksahRemote/` to their user agent. leksah
  then uses its narrow layout at any width, one pane at a time with the pane
  flipper and the ☰ menu, in landscape too.

## The phone is one more leksah window

The phone gets its own leksah window, like a second window on the Mac. Tap
an agent's card, or pick a terminal in the flipper, and that terminal moves
to the phone; pick it on the Mac and it moves back, with the Mac's keyboard
in it. A terminal is on one screen at a time, sized for that screen.

The phone's window becomes the key window (the one ⌘-keys, menus and "bring
here" act on) only when you touch it, not when it connects. When it goes,
key goes back to the Mac window you were using before.

- **Switching apps, locking the phone:** the app hangs up, and reconnects
  when you come back. leksah keeps the phone's window, terminals and all,
  for 10 minutes. After that its terminals and open files go to a window
  on the Mac. Quitting leksah meanwhile keeps them too, in a Mac window.
- **leksah restarting, the Mac asleep, the network gone:** a banner says
  "Reconnecting to leksah…", and the page reloads when leksah answers again.
  leksah, for its part, gives up on a phone that stops answering its pings
  rather than wait for it: after 20 seconds while leksah is sending it
  something, 40 seconds while the connection is idle.

While a terminal is on screen, a key bar at the bottom has the keys a phone
keyboard lacks: show/hide the keyboard, Esc, Tab, a sticky Ctrl (it applies
to the next key), arrows that repeat while held, and Enter. On iOS the
keyboard has no form bar (the ↑ ↓ ✓ strip web pages get), so the key bar
sits right on top of it.

The connection is kept light for the battery:
- **Idle:** leksah pings an idle phone every 12 seconds rather than every 3,
  and the page checks the connection only when you touch it or after 20
  quiet seconds. An idle phone exchanges a little over a kilobyte a minute.
- **Busy terminals:** output to the phone is drawn at most five times a
  second, except for 2 seconds after each key you type there, so typing
  still echoes at once.
- **Typing:** each key goes to the terminal in a plain HTTPS request that
  the page doesn't wait on. The page checks leksah's shortcuts itself, so
  ordinary keys cost no extra round trip.
- **Labels:** tab names, badges and counts are sent to the phone only when
  they change.

Pinch the Workspace or tmux tree to zoom it; each tree keeps its own size,
remembered on the phone. On a touch-only screen the trees start at 120%, so
their rows are big enough to tap. (On the Mac, a trackpad pinch or a
ctrl-scroll does the same.)

A phone loads the editor and terminal code (about 1.8 MB) as ordinary files
that it caches, so only the first launch after a leksah update fetches it.
leksah's websocket traffic is compressed too.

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
  without asking. The token is then inside the app bundle, and in `build/` on
  the Mac. Pairing with Paste is better; keep such builds to your own devices.
- **`DEVICE`:** the device to install on. Give it after `--install`, or in
  `LEKSAH_IOS_DEVICE`, as a name or an identifier from
  `xcrun devicectl list devices`.

Without one, `--install` picks the iPhone or iPad to use:
- **Connected:** the one devicectl is connected to, by cable or by a network
  link that is already up.
- **In reach:** else the one paired device in reach. Other people's phones
  and your iPad count too, if they are nearby.
- **Last used:** else the one it last installed to, if that is in reach.

If none of those settles it, it lists the candidates. A network install that
drops at once ("disconnected immediately after connecting") is tried once
more. The app is relaunched after installing, even if it was running.

`build.sh` generates `Leksah.xcodeproj` from `project.yml`, only when
`project.yml` or the files under `Leksah/` have changed. Regenerating
needlessly made Xcode recheck the whole project. A build with nothing
changed takes about 1.5 seconds, and one Swift file changed about 3. The
project is not committed. You can open it in Xcode after a build. For a
clean build, delete `build/` and `Leksah.xcodeproj` first.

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

### Without a phone

`shell.nix { withEmulator = true; }` adds the Android emulator and an API 35
system image for this machine's architecture (a few GB):

```
cd mobile/android
nix develop --impure --expr "import $(pwd)/shell.nix { withEmulator = true; }"
echo no | avdmanager create avd -n leksah-test \
  -k "system-images;android-35;google_apis;arm64-v8a" -d pixel_6
emulator -avd leksah-test &        # add -no-window to run it headless
adb wait-for-device && ./build.sh --install
```

The emulator reaches the Mac at its LAN address, so pair it with the
`https://192.168…` URL from `leksah-cmd remote url` (paste it into the app),
or scan the QR code with the emulator's virtual camera. The URL holds the
remote-access token: wipe the app's data when done (`adb shell pm clear
org.leksah.remote`), or delete the virtual device.

## Icons

Both apps' icons come from `leksah/osx/leksah-macapp.icns`:
- **iOS:** a full-bleed 1024×1024 PNG (`ios/Leksah/Assets.xcassets`). iOS
  rounds the corners itself.
- **Android:** an adaptive icon background (108dp, the glyph inside the safe
  zone), plus legacy mipmaps.

## Limits

- **Handoff:** with `LEKSAH_HANDOFF=1`, the successor instance serves on an
  ephemeral loopback port, with no HTTPS listener. Remote clients reach leksah
  only after a normal restart.
- **Android** has been built but not yet tried on a device. Its Scan QR
  Code needs Google Play services; without them, scan with the camera or
  paste the URL.
