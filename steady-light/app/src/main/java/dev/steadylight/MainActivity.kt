package dev.steadylight

import android.Manifest
import android.app.Activity
import android.content.Intent
import android.content.SharedPreferences
import android.hardware.Sensor
import android.hardware.SensorEvent
import android.hardware.SensorEventListener
import android.hardware.SensorManager
import android.net.Uri
import android.os.Build
import android.os.Bundle
import android.provider.Settings
import android.widget.Button
import android.widget.LinearLayout
import android.widget.ScrollView
import android.widget.SeekBar
import android.widget.Switch
import android.widget.TextView

class MainActivity : Activity(), SensorEventListener {
    private val sensors by lazy { getSystemService(SensorManager::class.java) }
    private lateinit var prefs: Prefs
    private lateinit var toggle: Switch
    private lateinit var status: TextView
    private val sliders = mutableListOf<Slider>()

    // SharedPreferences holds listeners weakly, so this must stay a field.
    private val prefsListener = SharedPreferences.OnSharedPreferenceChangeListener { _, _ -> showSettings() }

    override fun onCreate(savedInstanceState: Bundle?) {
        super.onCreate(savedInstanceState)
        prefs = Prefs(this)

        val pad = (20 * resources.displayMetrics.density).toInt()
        val page = LinearLayout(this).apply {
            orientation = LinearLayout.VERTICAL
            setPadding(pad, pad, pad, pad)
        }
        toggle = Switch(this).apply {
            text = "Adaptive brightness"
            textSize = 20f
            setOnClickListener { onToggle(isChecked) }
        }
        page.addView(toggle)
        page.addView(text("Moving the phone's brightness slider turns this off. Turn it back on here or with the Quick Settings tile."))
        status = text("Waiting for the light sensor", 18f)
        page.addView(status)

        page.addView(text("Response", 18f))
        sliders += Slider(page, 0, 100, { "Never go below $it%" }, { prefs.minimum }) { prefs.minimum = it }
        sliders += Slider(page, 0, 100, { "Ignore changes smaller than ${it / 10f}%" }, { prefs.threshold }) { prefs.threshold = it }
        sliders += Slider(page, 0, 100, { "Brightening time ${it / 10f} s" }, { prefs.brightenTime }) { prefs.brightenTime = it }
        sliders += Slider(page, 0, 300, { "Darkening time ${it / 10f} s" }, { prefs.darkenTime }) { prefs.darkenTime = it }
        page.addView(text("Brightness at each light level", 18f))
        Curve.LUX_POINTS.forEachIndexed { i, lux ->
            sliders += Slider(page, 0, 100, { "$lux lux: $it%" }, { prefs.curvePercent[i] }) {
                prefs.curvePercent = Curve.withPoint(prefs.curvePercent, i, it)
            }
        }

        page.addView(Button(this).apply {
            text = "Reset to defaults"
            setOnClickListener { prefs.resetTuning() }
        })

        setContentView(ScrollView(this).apply {
            fitsSystemWindows = true
            addView(page)
        })
    }

    override fun onResume() {
        super.onResume()
        prefs.store.registerOnSharedPreferenceChangeListener(prefsListener)
        showSettings()
        val sensor = sensors.getDefaultSensor(Sensor.TYPE_LIGHT)
        if (sensor == null) status.text = "This phone has no light sensor"
        else sensors.registerListener(this, sensor, SensorManager.SENSOR_DELAY_UI)
    }

    override fun onPause() {
        super.onPause()
        sensors.unregisterListener(this)
        prefs.store.unregisterOnSharedPreferenceChangeListener(prefsListener)
    }

    override fun onSensorChanged(event: SensorEvent) {
        val lux = event.values[0]
        val percent = prefs.tuning().level(logLux(lux)) * 100
        status.text = "Sensor: %.1f lux, target %.0f%%".format(lux, percent)
    }

    override fun onAccuracyChanged(sensor: Sensor?, accuracy: Int) = Unit

    private fun onToggle(on: Boolean) {
        if (!on) {
            BrightnessService.turnOff(this)
        } else if (!Settings.System.canWrite(this)) {
            toggle.isChecked = false
            startActivity(Intent(Settings.ACTION_MANAGE_WRITE_SETTINGS, Uri.parse("package:$packageName")))
        } else {
            if (Build.VERSION.SDK_INT >= 33) requestPermissions(arrayOf(Manifest.permission.POST_NOTIFICATIONS), 0)
            BrightnessService.turnOn(this)
        }
    }

    private fun showSettings() {
        toggle.isChecked = prefs.enabled
        sliders.forEach { it.show() }
    }

    private fun text(value: String, size: Float = 14f) = TextView(this).apply {
        text = value
        textSize = size
        setPadding(0, (12 * resources.displayMetrics.density).toInt(), 0, 0)
    }

    private inner class Slider(
        page: LinearLayout,
        min: Int,
        max: Int,
        private val label: (Int) -> String,
        private val read: () -> Int,
        write: (Int) -> Unit,
    ) {
        private val caption = text("")
        private val bar = SeekBar(this@MainActivity).apply {
            this.min = min
            this.max = max
            setOnSeekBarChangeListener(object : SeekBar.OnSeekBarChangeListener {
                override fun onProgressChanged(bar: SeekBar, value: Int, fromUser: Boolean) {
                    if (fromUser) write(value)
                }
                override fun onStartTrackingTouch(bar: SeekBar) = Unit
                override fun onStopTrackingTouch(bar: SeekBar) = Unit
            })
        }

        init {
            page.addView(caption)
            page.addView(bar)
        }

        fun show() {
            val value = read()
            caption.text = label(value)
            bar.contentDescription = label(value)
            if (bar.progress != value) bar.progress = value
        }
    }
}
