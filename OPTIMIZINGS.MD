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
- **Retrigger, effect 1F** (`:2033`): replace with a per-track countdown.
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

## Measured results

Raster lines per frame inside `_IntHandler`, whole song `9-BIT_Techno_STRIPPED.med` (MMD2, 122 ticks/s, CIA), on a simulated 7.09 MHz 68000 without bus contention. Not measured on hardware. `SHOW_RASTER_USAGE` itself is included (about 1 line).

| Build | Lines per frame |
|---|---|
| `OPTM_GLOBAL=0` | 42.1 |
| Optimizations 1-6 as first written, without 6a | 31.1 |
| Current flags | 21.8 |

Lines per frame lost by turning off a single flag (first 90 s): `OPTM_BPM_TIMER` 4.8, `OPTM_CACHE_ROW_PTRS` 3.0, `OPTM_SKIP_EMPTY_FX` 2.9, `OPTM_DMA_WAIT` 2.4, `OPTM_UNROLL_TRACKS` 2.0, `OPTM_NO_DIVU` 0.3, the others 0.1 or less.

The DMA wait is the biggest cost of a tick where a note triggers, but this song has only about 7 of those per second, so it is a small part of the average. It still decides the peak.

## Bugs found along the way

- **Blocks with more than `MAX_NUMTRACKS` tracks** (fixed): the loops ran over `numtracks`, past the end of `trackdataptrs`. With 5 tracks the "track struct" was at address 5, so the player wrote over the CPU exception vectors, and a 68000 stops with an address error. Now only the first `MAX_NUMTRACKS` tracks are played. Commands on the other tracks are ignored, including tempo and jumps.
- **6a repeated notes** (fixed): the unrolled loops always read 4 tracks, so in a block with 2 tracks channels 2 and 3 played the next row. They are now used only when there are 4 tracks to play.

- **Period clamp never applies** (`:790-792`): in `synth_start`, `MOVEQ #113,D1` should be `MOVEQ #113,D5`. As written, synth periods below 113 go straight to the hardware.
- **`SKIP_TO_NEXT` aborts the loop** (`:1194`): `BRA.S DoPreFX` returns from the whole `DoPreFXLoop`, so the remaining tracks and pages are skipped and `trk_fxtype` is never set. This only matters when `SKIP_TO_NEXT` is enabled.

## Suggested order

1. Fix #1 first: by far the biggest gain on a plain 68000.
2. Then #2, #3 and #4: each saves a few hundred cycles per tick.
3. Then the rest.

Implement them one at a time, so each change can be tested by ear in isolation.
