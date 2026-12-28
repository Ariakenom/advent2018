package dev.steadylight

import org.junit.Assert.assertEquals
import org.junit.Assert.assertTrue
import org.junit.Test

class SmootherTest {
    private val curve = Curve(Curve.DEFAULT_PERCENT.map { it / 100f })

    private fun smoother(threshold: Float = 0.015f) = Smoother(Tuning(curve, 0.2f, threshold, 0.5f, 5f))

    private fun Smoother.settle(): List<Float> = buildList {
        repeat(2000) {
            if (settled) return@buildList
            step(0.05f)
            add(output!!)
        }
        error("did not settle")
    }

    @Test fun `curve hits its points and rises between them`() {
        Curve.LUX_POINTS.forEachIndexed { i, lux ->
            assertEquals(Curve.DEFAULT_PERCENT[i] / 100f, curve.at(logLux(lux.toFloat())), 1e-4f)
        }
        val values = (0..30000 step 10).map { curve.at(logLux(it.toFloat())) }
        assertEquals(values.sorted(), values)
    }

    @Test fun `moving a point keeps the curve rising`() {
        assertEquals(listOf(12, 35, 90, 90, 90, 95, 100), Curve.withPoint(Curve.DEFAULT_PERCENT, 2, 90))
        assertEquals(listOf(12, 20, 20, 20, 80, 95, 100), Curve.withPoint(Curve.DEFAULT_PERCENT, 3, 20))
    }

    @Test fun `slider conversion covers the whole setting range in order`() {
        assertEquals(1, sliderToSetting(0f))
        assertEquals(255, sliderToSetting(1f))
        val values = (0..100).map { sliderToSetting(it / 100f) }
        assertEquals(values.sorted(), values)
    }

    @Test fun `first reading applies at once`() {
        val s = smoother()
        s.onLux(200f)
        assertEquals(0.64f, s.output!!, 1e-4f)
    }

    @Test fun `one reading is enough to complete a smooth fade`() {
        val s = smoother()
        s.onLux(50f); s.settle()
        s.onLux(1000f)
        val fade = s.settle()
        assertEquals(0.80f, fade.last(), 1e-3f)
        assertEquals(fade.sorted(), fade)
        assertTrue(fade.zipWithNext().all { (a, b) -> b - a < 0.04f })
    }

    @Test fun `never goes below the minimum`() {
        val s = smoother()
        s.onLux(0f)
        assertEquals(0.2f, s.output!!, 0f)
        s.onLux(1000f); s.settle()
        s.onLux(0f)
        val fade = s.settle()
        assertEquals(0.2f, fade.last(), 0f)
        assertTrue(fade.all { it >= 0.2f })
    }

    @Test fun `brightens fast and darkens slowly`() {
        val s = smoother()
        s.onLux(50f); s.settle()
        s.onLux(1000f)
        val up = s.settle().size
        s.onLux(50f)
        assertTrue(s.settle().size > 8 * up)
    }

    @Test fun `small changes are followed`() {
        val s = smoother()
        s.onLux(100f); s.settle()
        val before = s.output!!
        s.onLux(130f)
        assertTrue(s.settle().last() > before)
    }

    @Test fun `changes below the threshold do not move the output`() {
        val s = smoother()
        s.onLux(100f); s.settle()
        val before = s.output!!
        for (lux in listOf(103f, 98f, 102f, 97f)) {
            s.onLux(lux)
            assertTrue(s.settle().all { it == before })
        }
    }

    @Test fun `small drifts add up`() {
        val s = smoother()
        s.onLux(100f); s.settle()
        var lux = 100f
        repeat(50) { lux *= 1.03f; s.onLux(lux); s.settle() }
        assertEquals(curve.at(logLux(lux)), s.output!!, 0.015f)
    }
}
