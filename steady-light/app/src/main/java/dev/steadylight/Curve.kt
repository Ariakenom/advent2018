package dev.steadylight

import kotlin.math.exp
import kotlin.math.log10
import kotlin.math.roundToInt

/** Perceived brightness is close to logarithmic in lux; the +1 keeps darkness finite. */
fun logLux(lux: Float): Float = log10(lux.coerceAtLeast(0f) + 1f)

/** Maps lux to a brightness-slider position (0..1) by interpolating between points in log-lux. */
class Curve(private val levels: List<Float>) {
    init {
        require(levels.size == LUX_POINTS.size)
    }

    fun at(logLux: Float): Float {
        val upper = LOG_POINTS.indexOfFirst { it >= logLux }
        if (upper == 0) return levels.first()
        if (upper == -1) return levels.last()
        val x0 = LOG_POINTS[upper - 1]
        val t = (logLux - x0) / (LOG_POINTS[upper] - x0)
        return levels[upper - 1] + t * (levels[upper] - levels[upper - 1])
    }

    companion object {
        val LUX_POINTS = listOf(0, 5, 50, 200, 1000, 5000, 20000)
        val DEFAULT_PERCENT = listOf(12, 35, 52, 64, 80, 95, 100)
        private val LOG_POINTS = LUX_POINTS.map { logLux(it.toFloat()) }

        /** Sets one point, moving its neighbours where needed so brighter light never dims the screen. */
        fun withPoint(percents: List<Int>, index: Int, value: Int): List<Int> =
            percents.mapIndexed { i, p ->
                when {
                    i < index -> minOf(p, value)
                    i > index -> maxOf(p, value)
                    else -> value
                }
            }
    }
}

/**
 * Converts a slider position to the 1..255 value of Settings.System.SCREEN_BRIGHTNESS. Uses the
 * same hybrid log-gamma shape as Android's own slider, so percentages here match what it shows.
 */
fun sliderToSetting(position: Float): Int {
    val x = position.coerceIn(0f, 1f)
    val linear = if (x <= 0.5f) (x / 0.5f) * (x / 0.5f) else exp((x - 0.55991073f) / 0.17883277f) + 0.28466892f
    return (1 + linear / 12f * 254).roundToInt().coerceIn(1, 255)
}
