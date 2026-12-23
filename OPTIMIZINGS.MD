# Speed optimizations for plain 68000

Analysis of `med/MED_PlayRoutine.i`.

The cycle counts are for a 7.09 MHz PAL 68000 (about 454 cycles per raster line, about 141,800 per frame), with the current settings (`SYNTH=1`, `VBLANK=1`, `INSTR_TRACKING=1`, `HOLD=0`). They are estimates from the instruction timing tables. For measured totals see [Measured results](#measured-results).

## 1. The DMA wait in `_Wait1line` is the biggest cost

`med/MED_PlayRoutine.i:2157` and `_StartDMA` at `:2202-2211`.

```
.Wl0: MOVE.B $dff007,D0   ;16
.Wl1: CMP.B  $dff007,D0   ;16
      BEQ.S  .Wl1         ;8 (falls through)
      DBF    D1,.Wl0      ;10
```

This loop counts how many times it sees the beam's horizontal position change. It does not count how much time has passed. On a 68000 each pass takes about 50 cycles, and the position always changes between two reads, so every pass counts.

- **First wait (before DMA on):** 161 passes, because `SYNTH` doubles the count. That is about 8,000 cycles, roughly 18 lines.
- **Second wait (before loop pointers):** 81 passes, about 4,000 cycles, roughly 9 lines.
- **Total:** about 27 raster lines, or 8–9% of the frame, spent busy-waiting on every tick where any note triggers. Chip-bus contention from bitplane DMA makes it worse.

On a fast CPU the same loop finishes in under a line. That means the wait is far too long on a 68000 and may be too short on accelerated machines. This could explain the "some notes are triggered higher in pitch" bug on the Vampire listed in the README, but that is only a hypothesis.

Fixes, from best to simplest:

- **Don't wait at all: split the work.** Calls already come once per VBlank. Set DMA on at the end of tick N and write `trk_sampleptr`/`trk_samplelen` at the start of tick N+1. The only downside: a one-shot sample shorter than a frame of playback can replay its start once. Alternatively, put a copper interrupt (or a CIA-B one-shot timer) a few lines after VBlank to do phase 2. That works well in a demo because the copper list is under our control.
- **Wait a fixed time.** If the busy-wait stays, count elapsed raster lines with `$dff006` (VHPOSR), or poll a CIA timer, rather than counting changes. Then the delay is the same on every CPU. About 2–5 lines is typical, so tune it with the lowest-pitched samples.
- **Overlap the first wait with real work.** DMA is switched off inside `_PlayNote` (`:304`), and all the remaining FX processing runs after that. Subtract that elapsed time from the first wait, or switch off DMA for all channels earlier in the tick.

## 2. Work redone on every tick that only changes once per row

- `DoFX` (`:1494-1511`) calls `GetBlockAddr`, `StoreBlockDims` and `GetCmdPointer` on every tick, for every command page. `GetCmdPointer` includes a `MULU`, which costs 38–70 cycles. `fxplineblk` only changes on a row change, so compute the command pointer(s) once in `AdvSngPtr` and store them. That saves about 250–350 cycles per tick.
- `DoPreFXLoop` (`:1167-1171`) computes the row address again with another `MULU`, even though `GetNoteDataAddr` has just produced it in A3. On page 0, the command pointer is simply note pointer + 2.
- With `MAX_NUMTRACKS=4`, the `MULU numtracks` multiplications at `:1644` and `:1579` can become `LSL.W #4` (line × 16 bytes). This only holds if every block has exactly 4 tracks, and the current code already overruns `trackdataptrs` if a block has more.

## 3. Divisions (`DIVU`, about 140 cycles each) running every tick

- **Arpeggio** (`:1808`, `DIVU #3`): replace with a 32-byte modulo-3 lookup table indexed by the counter, or a per-track counter that cycles 0, 1, 2.
- **Retrigger, effect 1F** (`:2033`): a per-track countdown was tried and taken out again. It is wrong when one track has 1F on two command pages, and 1F is rare, so it keeps its `DIVU`.
- **Triplet commands FF4/FF5** (`:2129`, `:2138`): `tempo2/3` only changes with effect 09, so compute it there and store it.

## 4. Skip empty effect slots before dispatching

`DoFX` calls `ChannelFX` for every track on every tick (`:1532`). An empty slot still costs about 80 cycles (BSR, table lookup, JMP, `.fx_00`, TST, RTS), which is about 320 cycles per tick for 4 tracks. Add this before the BSR:

```
MOVE.W (A3),D0   ; cmd+data, word-aligned on page 0
BEQ.S  .skip
```

Also check `trk_fxtype` before reading the command bytes. The `BGT.S` at `:1529` is redundant because the `BNE.S` after it already covers that case.

## 5. Interrupt entry and exit

- `MOVEM.L D2-D7/A2-A6` (`:804`) saves 11 registers before the early-exit checks at `:811-823` (bpm counter, no module, stopped). Do those checks first, then save registers.
- Exec interrupt servers may freely use D0/D1/A0/A1/A5/A6. When the routine runs through `AddIntServer`, only D2-D7/A2-A4 need saving, which saves about 32 cycles. This only applies to the exec path; if `_IntHandler` is called directly, keep the full save.
- Going through exec's VERTB server chain adds dispatch overhead. Since Photon's wrapper is in use, set `VBLANK=0` and `CIAB=0` and call `_IntHandler` from our own level-3 handler. It already does `LEA DB,A6` in that mode.

## 6. Smaller savings, worth having when combined

- **Unroll the 4-track loops** at `:857`, `:938`, `:1485`, `:1514`, `:1544` and in `.pushnewvals`. Using a fixed `T03SZ` step instead of `(A1)+` plus `CMP.W numtracks-DB(A6),D7` saves about 20–30 cycles per iteration. `_StartDMA` can inline the four `BSR .pushnewvals` calls.
- **Avoid absolute addresses in hot code.** `MED_SONG_POS`, `MED_BLOCK_LINE`, `MED_STEPSEQ_POS`, `MED_TRK_0_INST` and `MED_TRK_0_COUNT` all sit after `DB`, so use `xxx-DB(A6)` instead of 32-bit absolute addresses. That saves about 4 cycles per access.
- **Instrument tracking** (`:854`, `:898-900`, `:932`): `MOVEM.L A2,-(SP)` with one register is slower than `MOVE.L`. Replace `MOVE.B D3,(A2)+ / MOVE.B D0,(A2) / SUBQ #1,A2` with `MOVE.B D3,(A2)` and `MOVE.B D0,1(A2)`.
- **Note loop** (`:945/956`): A1 is pushed and popped for every note played. Use a register that `_PlayNote` doesn't touch, or reload the pointer from D7.
- **`UpdatePerVol`** (`:2067`): the `MOVEQ #0,D0` is unnecessary because only a byte is written.
- **Multiplications in synths and vibrato** (`:655`, `:783`, `:1863`, `:1901`): if the memory can be spared, a 65×65-byte volume table (about 4 KB) and pre-scaled sine tables would replace them with lookups.
- **Format checks:** if the demos only use MMD1 or only MMD2, make the `CMP.B #'2',3(A2)` checks (`:1010` and others) a compile-time choice.

## 7. One CIA interrupt per tick in BPM mode

In BPM mode `_SetTempo` ran the CIA timer 4x faster than the tick rate, and `bpmcounter` threw away 3 interrupts out of 4. At 153 BPM with 8 lines per beat that is 490 interrupts per second for 122 ticks. `OPTM_BPM_TIMER` uses the 4x longer period directly. It falls back to 4 interrupts per tick when the period doesn't fit the 16-bit timer (tempo x LPB below 110).

## 8. Where the raster spikes come from

With CIA timing the player runs 122 ticks per second on this song (BPM 153, 8 lines per beat), so a 50 Hz frame holds 2 or 3 ticks. 5 ticks out of 6 only run the effects (about 8 lines each). The tick that reads a new row and triggers 3-4 notes cost about 32-34 lines. A frame holding that row tick plus 1-2 effects ticks reached 49-53 lines. Those frames are the spikes, mostly in blocks 12 and 17-24 (62-99 s): rows 0/16/32/48, 3-4 channels triggered, often with the hybrid synth instrument.

Cost of the worst row tick (33.9 lines), by routine: `_PlayNote` 5.7 (3 notes), read and play code in `_IntHandler` 5.0, `_DMAWaitLines` 3.4, `DoFX` 3.0, `synth_start` 2.9, `UpdatePerVol` 2.5, `DoPreFXLoop` 2.4, `handleSynthnote` 1.6, `DoPreFX` 1.4, `AdvSngPtr` 1.1, the rest under 1 line each.

Flags 9-12 below cut both parts: the row tick (15.7 lines average now) and the effects ticks that share its frame (5.6 lines average).

## 9. DMA wait from Paula's interrupt requests (`OPTM_DMA_IRQWAIT`, `OPTM_DMA_QUICKOFF`)

Only with `OPTM_DMA_WAIT=1`.

- **`OPTM_DMA_IRQWAIT`:** the second wait (DMA on, then the loop pointers) no longer counts lines. Paula sets the channel's AUDx bit in INTREQ once it has copied AUDxLC/AUDxLEN after DMA on (HRM, audio interrupts; this happens even with INTENA off). `_StartDMA` clears the bits of the restarted channels just after DMA on, then polls INTREQR until they are set: about half a line instead of 1-2. The clear must come after DMA on: a loop end still pending in Paula when the channel stopped is raised at that moment, before AUDxLC has been copied. If the bits never come (for example, an audio interrupt handler clears them), the old fixed wait is the timeout. If your program uses audio interrupts, set it to 0.
- **`OPTM_DMA_QUICKOFF`:** the first wait (from the last DMA stop) starts with one `SUB.L` of the two VPOSR:VHPOSR values. When the channels have clearly been off long enough, which is the usual case, `_DMAWaitOff` is not called.

**How long a channel must stay off.** After DMA off, Paula plays the current word to its end: two sample periods, about 1.3 lines at period 151 but 6.8 at 775 and 19.4 at 2200. If DMA goes on again before that, the channel does not restart and the note is lost. So every DMA stop records the period that was playing (`DMAoffper`), and the first wait is 2.25 x the longest one, plus `OPTM_DMA_WAIT_LINES` lines of safety (default 1). It counts from the stop, so most of the time the note processing has already covered it.

## 10. Precalculated note table (`OPTM_NOTE_TABLE`)

`_PlayModule` precalculates, for each sample and hybrid instrument, what a note writes: sample start and length, loop start and length. A note then does a few table reads instead of the instrument address, stereo, repeat/replen and flags work: about 0.7 lines less per sample note and 1 line per hybrid note. Stereo and multi-octave samples, sample offset (19), MIDI and tracks 4 and up use the normal code. The table takes 1008 bytes. If instruments are changed at run time, call `_PlayModule` again.

## 11. Row tick (`OPTM_ROW_CURSOR`, `OPTM_RDTRK_FAST`, `OPTM_PREFX_FAST`)

- **`OPTM_ROW_CURSOR`:** `AdvSngPtr` already computes the next row's address for the hold check. It is kept, keyed by block and line, so the next row tick needs no `GetBlockAddr`, `StoreBlockDims` or `MULU`. Inside a block the next line is row + stride. Command pages come from the page table stored per block. MMD1/MMD2 only.
- **`OPTM_RDTRK_FAST`:** hold, decay, finetune and output device of each instrument are packed in a 504-byte table built by `_InitModule`. Reading a note costs one `MOVE.L` and one `MOVE.B` instead of four byte copies.
- **`OPTM_PREFX_FAST`:** `DoPreFXLoop` is unrolled for 4 tracks with fixed offsets, so an empty command slot costs almost nothing. The 0C decimal volume comes from a 128-byte table instead of `MULU #10`.

## 12. Every tick (`OPTM_FAST_DOFX`, `OPTM_VOL_TABLE`, `OPTM_RASTER_INLINE`)

- **`OPTM_FAST_DOFX`:** a 4-track `DoFX` path. Hold and fade are tested inline, and `HoldAndFade` is only called when something counts. `UpdatePerVol` is inlined with fixed register addresses. Period and volume adjusts are only cleared when set. The conditions are checked once per row, not every tick. This is the biggest single gain: every effects tick costs about 2 lines less.
- **`OPTM_VOL_TABLE`:** the `MULU trk_trackvol` of every channel on every tick becomes a read from a 512-byte table, built when the module starts.
- **`OPTM_RASTER_INLINE`:** the end of the raster monitor is inlined and DB-relative, so `SHOW_RASTER_USAGE` costs about 60 cycles less per interrupt.

All of these give exactly the same audio register writes as the original player; see the next section for how this was checked.

## Measured results

Raster lines per frame inside `_IntHandler`, whole song `9-BIT_Techno_STRIPPED.med` (MMD2, 122 ticks/s, CIA), on a simulated 7.09 MHz 68000 without bus contention. Not measured on hardware. `SHOW_RASTER_USAGE` itself is included (about 1 line). *p99* is the frame that 99% of frames stay under; *max* is the worst frame of the song.

| Build | Mean | p99 | Max |
|---|---|---|---|
| `OPTM_GLOBAL=0` (original) | 42.0 | 88.7 | 96.0 |
| Optimizations 1-7 | 21.8 | 44.3 | 53.1 |
| Optimizations 1-12 (current flags) | 14.8 | 29.5 | 38.3 |

The row tick went from 23.6 lines on average to 15.7. Its worst case is a single tick of 33.6 lines, where two very low notes (period 2200) are replaced and Paula needs 19 lines to finish them; the next worst is 26.6. The effects ticks went from 8.2 to 5.6.

Effect of turning off a single new flag (mean / p99 / max): `OPTM_FAST_DOFX` 20.0 / 36.7 / 50.3, `OPTM_VOL_TABLE` 15.7 / 30.8 / 46.0, `OPTM_ROW_CURSOR` 15.4 / 31.1 / 39.3, `OPTM_DMA_IRQWAIT` 15.1 / 31.0 / 39.4, `OPTM_RASTER_INLINE` 15.0 / 29.7 / 38.5, `OPTM_NOTE_TABLE` 15.0 / 32.5 / 47.2, `OPTM_PREFX_FAST` 15.0 / 30.2 / 39.1, `OPTM_RDTRK_FAST` 14.8 / 30.0 / 45.9, `OPTM_DMA_QUICKOFF` 14.8 / 30.2 / 38.3.

Other songs, before and after 8-12 (mean / max): `mammagamma` 9.5 / 30.5 to 6.2 / 22.0, `octamed_test` 9.6 / 29.9 to 5.9 / 23.0, `playroutine_test` 9.9 / 27.4 to 6.8 / 19.1.

Lines per frame lost by turning off one of flags 1-7 (first 90 s, measured before 8-12 existed): `OPTM_BPM_TIMER` 4.8, `OPTM_CACHE_ROW_PTRS` 3.0, `OPTM_SKIP_EMPTY_FX` 2.9, `OPTM_DMA_WAIT` 2.4, `OPTM_UNROLL_TRACKS` 2.0, `OPTM_NO_DIVU` 0.3, the others 0.1 or less.

**How it was checked.** For every tick, the audio register and DMACON writes are compared with the original player (`OPTM_GLOBAL=0`), in the simulator:
- the 5 songs in `med/`, with 31 flag combinations (`PLAYMMD0`, `HOLD`, `RELVOL`, `SYNTH`, VBLANK, each OPTM flag off...);
- about 140 generated test songs, in five flag sets each: note delay and retrigger, hold and fade, jumps and pattern breaks, block delay, tempo changes, `tempo2` 1 and 2, 2-5 command pages, MMD0, stereo, sample offset, transposes, synth commands.

The same register writes are not enough: when they happen matters too. So the simulator also has a model of Paula's channel state machine (after WinUAE's cycle-exact one) and checks that every DMA on really starts the channel, at the address and length set for that note. It runs at 5 CPU speeds, from 1.3 times slower to 10 times faster than a 68000. In the songs in `med/` no note is lost; in the generated songs, only notes after periods no instrument can play (0 or above 4095), which the original loses too. A stopped channel is always idle at least 1 line before it restarts.

**Tried, not used.** Precalculating the next row during a quiet effects tick, in a frame that has no row tick. On the earlier version it lowered the worst frame from 53.1 to 47.5 lines, but it raised the mean by 2 lines and needed about 2 KB of code duplicating the row reading. Flags 9-12 gave more without those costs.

## Bugs found along the way

- **Blocks with more than `MAX_NUMTRACKS` tracks** (fixed): the loops ran over `numtracks`, past the end of `trackdataptrs`. With 5 tracks the "track struct" was at address 5, so the player wrote over the CPU exception vectors, and a 68000 stops with an address error. Now only the first `MAX_NUMTRACKS` tracks are played. Commands on the other tracks are ignored, including tempo and jumps.
- **6a repeated notes** (fixed): the unrolled loops always read 4 tracks, so in a block with 2 tracks channels 2 and 3 played the next row. They are now used only when there are 4 tracks to play.
- **Lost or wrong notes on a 68000** (fixed): `OPTM_DMA_IRQWAIT` cleared the interrupt requests before DMA on, so a pending loop end could end the wait too early. The loop pointer then replaced the sample start, and the note played from the wrong address (54 of 3401 notes in `9-BIT_Techno_STRIPPED.med`). The first wait was also a fixed 2 lines, too short for low notes (6 notes lost). WinUAE does not show this with a 68020 or higher, because its workarounds for fast CPUs hide it (`usehacks()` in `audio.cpp`).
- **Silent first tick after loading** (fixed, also in the original player): `TTMPVOLOFFS` was 102, but `trk_tempvol` is at offset 101. Its start value `$ff` (no temporary volume) went into `trk_vibrAdjust` instead, so the first tick played at volume 0 with the period 256 too low, and notes on the first row were heard about 18 ms late. `proplayer.a` still has the old value.
- **Retrigger countdown** (fixed): with `OPTM_NO_DIVU`, two 1F commands on two command pages of the same track shared one countdown, so the retrigger came at different ticks than in the original. The countdown also reused the MIDI note byte of the track. 1F is back to `DIVU`.
- **Jump past the end of a shorter block** (fixed): after `1Dxx` to a line beyond the end of the next block, `OPTM_CACHE_ROW_PTRS` read the commands of the last line, but the original reads those of the line given (the notes come from the last line in both).
- **Also in the original:** with `MAX_NUMTRACKS` above 4 and `CHECK=0`, blocks with more than 4 tracks write to low memory. Out-of-range finetunes and extreme transposes read past the period tables. The optimized player behaves the same in those cases.

- **Period clamp never applies** (`:790-792`): in `synth_start`, `MOVEQ #113,D1` should be `MOVEQ #113,D5`. As written, synth periods below 113 go straight to the hardware.
- **`SKIP_TO_NEXT` aborts the loop** (`:1194`): `BRA.S DoPreFX` returns from the whole `DoPreFXLoop`, so the remaining tracks and pages are skipped and `trk_fxtype` is never set. This only matters when `SKIP_TO_NEXT` is enabled.

## Suggested order

1. Fix #1 first: by far the biggest gain on a plain 68000.
2. Then #2, #3 and #4: each saves a few hundred cycles per tick.
3. Then the rest.

Implement them one at a time, so each change can be tested by ear in isolation.
