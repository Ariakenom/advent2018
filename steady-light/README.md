# Steady Light

Adaptive brightness for Android 12 and later that follows small light changes, brightens
fast, darkens slowly and never goes below a minimum you choose. It needs no root and no network.

- Moving the phone's brightness slider, or turning on Android's own adaptive brightness, turns
  Steady Light off. It stays off until you turn it back on.
- Apps that set their own brightness, such as video players and QR code screens, keep it while they
  are on screen.

## Install

1. Build with `./gradlew assembleDebug` (needs JDK 17+ and the Android SDK, found through
   `ANDROID_HOME`).
2. Install with `adb install app/build/outputs/apk/debug/app-debug.apk`, or copy the APK to the
   phone and open it.
3. Open the app and turn on the switch. The first time, Android asks for permission to modify
   system settings; allow it, go back and turn on the switch again.
4. Optionally add the Steady Light tile to Quick Settings.

## Tuning

Changes apply immediately. Percentages match the phone's brightness slider.

| Control | Effect |
| --- | --- |
| Never go below | Lowest brightness, whatever the light |
| Ignore changes smaller than | Raise it if brightness wavers in steady light |
| Brightening time, Darkening time | Time to cover about two thirds of a change |
| Brightness at each light level | The curve from lux to brightness |

## Limits

Many phones reserve their extra-bright sunlight mode for Android's own adaptive brightness, so the
screen may be dimmer in direct sun with Steady Light on.

## Tests

`./gradlew testDebugUnitTest`
