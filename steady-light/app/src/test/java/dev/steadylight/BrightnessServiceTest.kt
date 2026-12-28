package dev.steadylight

import android.app.AppOpsManager
import android.app.Application
import android.content.Intent
import android.os.Looper
import android.os.Process
import android.provider.Settings
import android.provider.Settings.System.SCREEN_BRIGHTNESS
import android.provider.Settings.System.SCREEN_BRIGHTNESS_MODE
import org.junit.Assert.assertEquals
import org.junit.Assert.assertFalse
import org.junit.Assert.assertTrue
import org.junit.Before
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.Robolectric
import org.robolectric.RobolectricTestRunner
import org.robolectric.RuntimeEnvironment
import org.robolectric.Shadows.shadowOf
import org.robolectric.android.controller.ServiceController
import org.robolectric.annotation.Config
import java.time.Duration

@RunWith(RobolectricTestRunner::class)
@Config(sdk = [34])
class BrightnessServiceTest {
    private val app: Application = RuntimeEnvironment.getApplication()
    private val prefs = Prefs(app)

    private var brightness: Int
        get() = Settings.System.getInt(app.contentResolver, SCREEN_BRIGHTNESS)
        set(value) { Settings.System.putInt(app.contentResolver, SCREEN_BRIGHTNESS, value) }

    private var mode: Int
        get() = Settings.System.getInt(app.contentResolver, SCREEN_BRIGHTNESS_MODE)
        set(value) { Settings.System.putInt(app.contentResolver, SCREEN_BRIGHTNESS_MODE, value) }

    @Before fun setUp() {
        shadowOf(app.getSystemService(AppOpsManager::class.java)).setMode(
            AppOpsManager.OPSTR_WRITE_SETTINGS, Process.myUid(), app.packageName, AppOpsManager.MODE_ALLOWED
        )
        prefs.enabled = true
        brightness = 100
        mode = 0
    }

    private fun start(): ServiceController<BrightnessService> =
        Robolectric.buildService(BrightnessService::class.java).create().startCommand(0, 1)

    private fun pass(seconds: Long) = shadowOf(Looper.getMainLooper()).idleFor(Duration.ofSeconds(seconds))

    @Test fun `follows the light and stays on`() {
        val service = start().get()
        service.onLux(1000f); pass(1)
        assertEquals(sliderToSetting(0.80f), brightness)
        service.onLux(50f); pass(60)
        assertEquals(sliderToSetting(0.52f), brightness)
        assertTrue(prefs.enabled)
    }

    @Test fun `a manual change turns it off and is kept`() {
        val service = start().get()
        service.onLux(1000f); pass(1)
        brightness = 10; pass(1)
        assertFalse(prefs.enabled)
        assertTrue(shadowOf(service).isStoppedBySelf)
        service.onLux(5000f); pass(30)
        assertEquals(10, brightness)
    }

    @Test fun `a manual change during a fade is kept`() {
        val service = start().get()
        service.onLux(50f); pass(5)
        service.onLux(20000f)
        shadowOf(Looper.getMainLooper()).idleFor(Duration.ofMillis(300))
        brightness = 5; pass(30)
        assertEquals(5, brightness)
        assertFalse(prefs.enabled)
    }

    @Test fun `turning on the system's adaptive brightness turns this off`() {
        start().get().onLux(1000f); pass(1)
        mode = 1; pass(1)
        assertFalse(prefs.enabled)
        assertEquals(1, mode)
    }

    @Test fun `taking over from the system's adaptive brightness is not a manual change`() {
        mode = 1
        val service = start().get()
        assertEquals(0, mode)
        service.onLux(1000f)
        brightness = 42 // The system storing its own last value.
        pass(5)
        assertTrue(prefs.enabled)
        assertEquals(sliderToSetting(0.80f), brightness)
    }

    @Test fun `rests while the screen is off and resumes without a fade`() {
        val service = start().get()
        service.onLux(50f); pass(5)
        app.sendBroadcast(Intent(Intent.ACTION_SCREEN_OFF)); pass(1)
        app.sendBroadcast(Intent(Intent.ACTION_SCREEN_ON)); pass(1)
        service.onLux(5000f)
        shadowOf(Looper.getMainLooper()).idleFor(Duration.ofMillis(100))
        assertEquals(sliderToSetting(0.95f), brightness)
    }

    @Test fun `tuning changes apply at once`() {
        val service = start().get()
        service.onLux(50f); pass(5)
        prefs.curvePercent = Curve.withPoint(prefs.curvePercent, 2, 70); pass(5)
        assertEquals(sliderToSetting(0.70f), brightness)
    }

    @Test fun `the notification action turns it off`() {
        val controller = start()
        controller.withIntent(Intent(BrightnessService.ACTION_TURN_OFF)).startCommand(0, 2)
        assertFalse(prefs.enabled)
        assertTrue(shadowOf(controller.get()).isStoppedBySelf)
    }
}
