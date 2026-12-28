package dev.steadylight

import android.service.quicksettings.Tile
import org.junit.Assert.assertEquals
import org.junit.Test
import org.junit.runner.RunWith
import org.robolectric.Robolectric
import org.robolectric.RobolectricTestRunner
import org.robolectric.RuntimeEnvironment
import org.robolectric.annotation.Config
import org.robolectric.shadows.ShadowLooper

@RunWith(RobolectricTestRunner::class)
@Config(sdk = [34])
class AdaptiveTileTest {
    @Test fun `follows changes made while the panel is open`() {
        val prefs = Prefs(RuntimeEnvironment.getApplication())
        prefs.enabled = true
        val tile = Robolectric.buildService(AdaptiveTile::class.java).create().get()
        tile.onStartListening()
        assertEquals(Tile.STATE_ACTIVE, tile.qsTile.state)
        prefs.enabled = false
        ShadowLooper.idleMainLooper()
        assertEquals(Tile.STATE_INACTIVE, tile.qsTile.state)
    }
}
