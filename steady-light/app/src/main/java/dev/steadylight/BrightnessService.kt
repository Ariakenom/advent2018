package dev.steadylight

import android.app.Notification
import android.app.NotificationChannel
import android.app.NotificationManager
import android.app.PendingIntent
import android.app.Service
import android.content.BroadcastReceiver
import android.content.Context
import android.content.Intent
import android.content.IntentFilter
import android.content.SharedPreferences
import android.content.pm.ServiceInfo
import android.database.ContentObserver
import android.hardware.Sensor
import android.hardware.SensorEvent
import android.hardware.SensorEventListener
import android.hardware.SensorManager
import android.os.Handler
import android.os.IBinder
import android.os.Looper
import android.os.PowerManager
import android.os.SystemClock
import android.provider.Settings
import android.provider.Settings.System.SCREEN_BRIGHTNESS
import android.provider.Settings.System.SCREEN_BRIGHTNESS_MODE
import android.provider.Settings.System.SCREEN_BRIGHTNESS_MODE_AUTOMATIC
import android.provider.Settings.System.SCREEN_BRIGHTNESS_MODE_MANUAL
import kotlin.math.abs

/**
 * Follows the light sensor by writing the system brightness setting.
 *
 * An app that sets its own window brightness (video players, QR codes) overrides the system
 * setting for as long as its window shows, so such apps need no handling here. Never control
 * brightness through an overlay window: that would compete with those overrides.
 *
 * Any brightness value this service did not write came from the user, and turns the service off.
 */
class BrightnessService : Service(), SensorEventListener {
    private val handler = Handler(Looper.getMainLooper())
    private val sensors by lazy { getSystemService(SensorManager::class.java) }
    private lateinit var prefs: Prefs
    private lateinit var smoother: Smoother
    private var running = false
    private var lastWritten = 0
    private var acceptChangesUntil = 0L
    private var ticking = false
    private var lastTick = 0L

    private val tick = object : Runnable {
        override fun run() {
            // Ticks run late on a busy phone, so fades follow the clock instead of counting ticks.
            val now = SystemClock.elapsedRealtime()
            smoother.step((now - lastTick) / 1000f)
            lastTick = now
            apply()
            if (running && !smoother.settled) handler.postDelayed(this, TICK_MS) else ticking = false
        }
    }

    private val settingsObserver = object : ContentObserver(handler) {
        override fun onChange(selfChange: Boolean) {
            checkForManualChange()
        }
    }

    private val screenReceiver = object : BroadcastReceiver() {
        override fun onReceive(context: Context, intent: Intent) {
            if (intent.action == Intent.ACTION_SCREEN_ON) startSensing() else stopSensing()
        }
    }

    // SharedPreferences holds listeners weakly, so this must stay a field.
    private val prefsListener = SharedPreferences.OnSharedPreferenceChangeListener { _, key ->
        if (key != Prefs.ENABLED) {
            smoother.tuning = prefs.tuning()
            smoother.refresh()
            startTicking()
        }
    }

    override fun onBind(intent: Intent?): IBinder? = null

    override fun onStartCommand(intent: Intent?, flags: Int, startId: Int): Int {
        // Android requires every startForegroundService call to be followed by startForeground.
        startForeground(1, notification(), ServiceInfo.FOREGROUND_SERVICE_TYPE_SPECIAL_USE)
        prefs = Prefs(this)
        if (intent?.action == ACTION_TURN_OFF || !prefs.enabled || !Settings.System.canWrite(this)) {
            turnOff()
            return START_NOT_STICKY
        }
        if (!running) begin()
        return START_STICKY
    }

    private fun begin() {
        running = true
        smoother = Smoother(prefs.tuning())
        if (readSetting(SCREEN_BRIGHTNESS_MODE) == SCREEN_BRIGHTNESS_MODE_AUTOMATIC) {
            Settings.System.putInt(contentResolver, SCREEN_BRIGHTNESS_MODE, SCREEN_BRIGHTNESS_MODE_MANUAL)
            // Leaving automatic mode makes the system store its current brightness a moment later.
            acceptChangesUntil = SystemClock.elapsedRealtime() + MODE_SWITCH_MS
        }
        lastWritten = readSetting(SCREEN_BRIGHTNESS)
        for (name in listOf(SCREEN_BRIGHTNESS, SCREEN_BRIGHTNESS_MODE)) {
            contentResolver.registerContentObserver(Settings.System.getUriFor(name), false, settingsObserver)
        }
        prefs.store.registerOnSharedPreferenceChangeListener(prefsListener)
        registerReceiver(screenReceiver, IntentFilter(Intent.ACTION_SCREEN_ON).apply { addAction(Intent.ACTION_SCREEN_OFF) })
        if (getSystemService(PowerManager::class.java).isInteractive) startSensing()
        AdaptiveTile.refresh(this)
    }

    private fun startSensing() {
        sensors.unregisterListener(this)
        smoother.reset()
        sensors.getDefaultSensor(Sensor.TYPE_LIGHT)?.let {
            sensors.registerListener(this, it, SensorManager.SENSOR_DELAY_UI, handler)
        }
    }

    private fun stopSensing() {
        sensors.unregisterListener(this)
        handler.removeCallbacks(tick)
        ticking = false
    }

    override fun onSensorChanged(event: SensorEvent) = onLux(event.values[0])

    override fun onAccuracyChanged(sensor: Sensor?, accuracy: Int) = Unit

    internal fun onLux(lux: Float) {
        smoother.onLux(lux)
        startTicking()
    }

    private fun startTicking() {
        if (ticking || !running) return
        ticking = true
        lastTick = SystemClock.elapsedRealtime()
        handler.postDelayed(tick, TICK_MS)
    }

    private fun apply() {
        val value = sliderToSetting(smoother.output ?: return)
        // Checked before writing, so a change by the user is not overwritten before it is noticed.
        if (checkForManualChange() || value == lastWritten) return
        // The system may still be storing its own value; writing waits until that is over.
        val wait = acceptChangesUntil - SystemClock.elapsedRealtime()
        if (wait > 0) {
            handler.removeCallbacks(applyLater)
            handler.postDelayed(applyLater, wait)
            return
        }
        lastWritten = value
        try {
            Settings.System.putInt(contentResolver, SCREEN_BRIGHTNESS, value)
        } catch (_: SecurityException) {
            turnOff() // The user revoked the "modify system settings" permission.
        }
    }

    private val applyLater = Runnable { if (running) apply() }

    /** Returns true if the user has taken over, in which case the service is stopping. */
    private fun checkForManualChange(): Boolean {
        if (!running) return true
        val brightness = readSetting(SCREEN_BRIGHTNESS)
        if (SystemClock.elapsedRealtime() < acceptChangesUntil) {
            lastWritten = brightness
            return false
        }
        val systemAdaptive = readSetting(SCREEN_BRIGHTNESS_MODE) == SCREEN_BRIGHTNESS_MODE_AUTOMATIC
        // The system can store a value back one off, after converting it to a float and back.
        if (!systemAdaptive && abs(brightness - lastWritten) <= 1) return false
        turnOff()
        return true
    }

    private fun readSetting(name: String) = Settings.System.getInt(contentResolver, name, 0)

    private fun turnOff() {
        prefs.enabled = false
        end()
        stopForeground(STOP_FOREGROUND_REMOVE)
        stopSelf()
        AdaptiveTile.refresh(this)
    }

    private fun end() {
        if (!running) return
        running = false
        stopSensing()
        handler.removeCallbacks(applyLater)
        contentResolver.unregisterContentObserver(settingsObserver)
        prefs.store.unregisterOnSharedPreferenceChangeListener(prefsListener)
        unregisterReceiver(screenReceiver)
    }

    override fun onDestroy() = end()

    private fun notification(): Notification {
        getSystemService(NotificationManager::class.java).createNotificationChannel(
            NotificationChannel("running", "Running", NotificationManager.IMPORTANCE_MIN)
        )
        val open = PendingIntent.getActivity(
            this, 0, Intent(this, MainActivity::class.java), PendingIntent.FLAG_IMMUTABLE
        )
        val off = PendingIntent.getService(
            this, 0, Intent(this, BrightnessService::class.java).setAction(ACTION_TURN_OFF), PendingIntent.FLAG_IMMUTABLE
        )
        return Notification.Builder(this, "running")
            .setSmallIcon(R.drawable.ic_light)
            .setContentTitle("Adaptive brightness is on")
            .setContentIntent(open)
            .addAction(Notification.Action.Builder(null, "Turn off", off).build())
            .setOngoing(true)
            .build()
    }

    companion object {
        private const val TICK_MS = 50L
        private const val MODE_SWITCH_MS = 1500L
        const val ACTION_TURN_OFF = "dev.steadylight.TURN_OFF"

        /** Throws IllegalStateException if Android does not allow a start from the background. */
        fun turnOn(context: Context) {
            context.startForegroundService(Intent(context, BrightnessService::class.java))
            // startForegroundService only queues the start, so the service sees this value.
            Prefs(context).enabled = true
        }

        fun turnOff(context: Context) {
            Prefs(context).enabled = false
            context.stopService(Intent(context, BrightnessService::class.java))
            AdaptiveTile.refresh(context)
        }
    }
}
