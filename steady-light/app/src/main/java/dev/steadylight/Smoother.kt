package dev.steadylight

import kotlin.math.abs
import kotlin.math.exp

/** [minimum] and [threshold] are slider positions (0..1); the time constants are in seconds. */
data class Tuning(
    val curve: Curve,
    val minimum: Float,
    val threshold: Float,
    val brightenSeconds: Float,
    val darkenSeconds: Float,
) {
    fun level(logLux: Float): Float = maxOf(minimum, curve.at(logLux))
}

/**
 * Turns light readings into slider positions.
 *
 * Light sensors report only when the value changes, so [step] must be called on a timer until
 * [settled]; a fade cannot rely on further readings arriving.
 */
class Smoother(var tuning: Tuning) {
    private var reading: Float? = null
    private var smoothed = 0f
    private var fading = false

    var output: Float? = null
        private set

    var settled = true
        private set

    fun onLux(lux: Float) {
        val value = logLux(lux)
        if (reading == null) {
            smoothed = value
            output = tuning.level(value)
        }
        reading = value
        settled = false
    }

    /** Forgets the past, so that the next reading takes effect without a fade. */
    fun reset() {
        reading = null
        output = null
        fading = false
        settled = true
    }

    /** Re-evaluates the last reading, for when [tuning] has changed. */
    fun refresh() {
        if (reading == null) return
        fading = true
        settled = false
    }

    fun step(seconds: Float) {
        val target = reading ?: return
        val timeConstant = if (target > smoothed) tuning.brightenSeconds else tuning.darkenSeconds
        smoothed += (target - smoothed) * (1 - exp(-seconds / timeConstant.coerceAtLeast(0.01f)))
        if (abs(target - smoothed) < 0.005f) {
            smoothed = target
            settled = true
        }

        val wanted = tuning.level(smoothed)
        if (abs(wanted - output!!) >= tuning.threshold) fading = true
        if (fading) {
            output = wanted
            // Once a fade starts it runs to its end, instead of stopping a threshold short.
            if (settled) fading = false
        }
    }
}
