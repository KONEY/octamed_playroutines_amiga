# SHOW_RASTER_USAGE

The on-screen bars show **how many raster lines of CPU time the MED play routine takes in each video frame**. The longer the bar, the more time it used. They sit in the bottom border, just below the picture.

Set `SHOW_RASTER_USAGE` to 1 in `med/med_feature_control.i` to turn them on, 0 to leave all the measuring and drawing code out.

| From top to bottom | Meaning |
|---|---|
| Grey ticks | Ruler: one tick every 10 lines, from 0 to 80. Read each tick at its left edge. |
| **Red** (LAST) | Cost of the most recent frame. It jumps around, and gets longer when notes trigger. |
| **Yellow** (AVG) | Moving average over about 16 frames, so this is the typical cost. |
| **Orange** (PEAK) | Highest cost so far. Click the left mouse button to reset it. |

**Scale:** 1 raster line of time is 4 lores pixels of bar. A PAL frame has 313 lines, so 10 lines (one ruler step) is about 3.2% of the frame. A full bar is 80 lines, about 25%.

For example, if red reaches the third tick after zero, the last frame took about 30 lines, or nearly 10% of the frame.

## How it works

1. **Measuring:** `_IntHandler` saves the beam position (`$DFF004`) on entry and reads it again on exit. `_RasterUsageEnd` (`med/MED_PlayRoutine.i`, inlined at the exit when `OPTM_RASTER_INLINE` is set) subtracts the two, correcting for a wrap past the end of the frame. With `VBLANK=1`, this happens once per frame.
   With `CIAB=1` the number of calls per frame depends on the tempo, so they are added up, and the total is closed when the vsync counter (CIA-A TOD, `$BFE801`) changes. Before this, the bars showed single calls: in BPM mode 3 calls out of 4 were empty and pulled LAST and AVG close to zero, whatever the real load was.
2. **Storing:** it updates three variables, all in 8.8 fixed point, so `$0180` means 1.5 lines:
   - `MED_RASTER_LAST`: last frame
   - `MED_RASTER_AVG`: moving average
   - `MED_RASTER_PEAK`: highest seen, clear it to reset
3. **Drawing:** the main loop calls `__SET_RASTER_BAR` (`MED_PLAYROUTINE_TESTS.s`) for each value. This only patches the copper wait where the bar's colour ends, so no bitplanes or blitter are involved.

## Reading the bars correctly

- **They measure elapsed time, not pure CPU work.** The DMA busy-wait, bus contention and any interrupt that cuts in are all included.
- **The interrupt dispatch by exec and cia.resource isn't included.** Only the time inside `_IntHandler` is.
- **Very short bars aren't accurate.** The copper needs time between colour changes, so anything under about 4–5 lines is expected to look the same length. This comes from copper timing and hasn't been tested.
- **Bars stop at 80 lines.** For larger or exact values, read the `MED_RASTER_*` variables in a debugger.
- **PAL is assumed.** For NTSC, `RASTER_FRAME_LINES` must be 263, and the bars would be off-screen because they're drawn at lines 301–310. Even on PAL, overscan may need to be visible in the emulator or monitor.
- **The blue border while holding the left button is something else.** It's the older marker showing where the main loop finished.

## Measuring the optimizations

1. Build with `OPTM_GLOBAL` set to 0 and note the yellow and orange bars.
2. Rebuild with `OPTM_GLOBAL` set to 1 and compare the same part of the song.

Orange shows the spikes, the frames where a row with new notes lands. [OPTIMIZINGS.MD](OPTIMIZINGS.MD) explains where they come from and lists simulated values for `9-BIT_Techno_STRIPPED.med` to compare with: average 42 lines and worst frame 96 lines with `OPTM_GLOBAL` set to 0, against 14.8 and 38.3 with the current flags.
