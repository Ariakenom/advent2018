package dev.steadylight

import android.content.Context
import android.content.SharedPreferences

class Prefs(context: Context) {
    val store: SharedPreferences = context.getSharedPreferences("settings", Context.MODE_PRIVATE)

    var enabled: Boolean
        get() = store.getBoolean(ENABLED, false)
        set(value) = store.edit().putBoolean(ENABLED, value).apply()

    var curvePercent: List<Int>
        get() = store.getString("curve", null)?.split(",")?.map { it.toInt() } ?: Curve.DEFAULT_PERCENT
        set(value) = store.edit().putString("curve", value.joinToString(",")).apply()

    /** Slider percent that adaptive brightness never goes below. */
    var minimum: Int
        get() = store.getInt("minimum", 20)
        set(value) = store.edit().putInt("minimum", value).apply()

    /** Smallest change worth acting on, in tenths of a slider percent. */
    var threshold: Int
        get() = store.getInt("threshold", 15)
        set(value) = store.edit().putInt("threshold", value).apply()

    /** Fade time constants, in tenths of a second. */
    var brightenTime: Int
        get() = store.getInt("brighten", 5)
        set(value) = store.edit().putInt("brighten", value).apply()

    var darkenTime: Int
        get() = store.getInt("darken", 50)
        set(value) = store.edit().putInt("darken", value).apply()

    fun resetTuning() =
        store.edit().remove("curve").remove("minimum").remove("threshold").remove("brighten").remove("darken").apply()

    fun tuning() = Tuning(
        Curve(curvePercent.map { it / 100f }),
        minimum / 100f,
        threshold / 1000f,
        brightenTime / 10f,
        darkenTime / 10f,
    )

    companion object {
        const val ENABLED = "enabled"
    }
}
