# Speed optimizations for plain 68000

Analysis of `med/MED_PlayRoutine.i`. The switches (`OPTM_*`) are in `med/MED_optm_ctrl.i`, which `med/med_feature_control.i` includes.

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
- **`OPTM_DMA_FASTTMO`:** if the INTREQ clear comes just after Paula's copy, it erases the request (about 1 note tick in 10), and the poll then waited for its timeout of 1-2 lines. Paula copies at the channel's first audio DMA slot (hpos $0D-$13) after DMA on, so the timeout now ends as soon as the beam has passed those slots on the next line: about 0.8 line less on those ticks.
- **`OPTM_DMA_FASTPUSH`:** the loop pointers and lengths of the 4 channels go into registers before the poll, while the CPU only waits for Paula anyway. After the poll only the 8 writes are left: about 0.3 line less on 4-note ticks.

**How long a channel must stay off.** After DMA off, Paula plays the current word to its end: two sample periods, about 1.3 lines at period 151 but 6.8 at 775 and 19.4 at 2200. If DMA goes on again before that, the channel does not restart and the note is lost. So every DMA stop records the period that was playing (`DMAoffper`), and the first wait is 2.25 x the longest one, plus `OPTM_DMA_WAIT_LINES` lines of safety (default 1). It counts from the stop, so most of the time the note processing has already covered it.

**`OPTM_DMA_FASTEND` (modes 1 and 2).** With a low note that wait is long: at period 2200 one sample lasts about 9.7 lines, so the channel needs about 20 lines before it can restart. This was the spike near the long vocal sample in `9-BIT_Techno_STRIPPED.med` (75.3 s), where two channels at periods 2200 and 2071 get new notes. Now, when a channel stopped for a new note plays a period above 448, its AUDxPER is set to 124 right after DMA off. Paula ends the sample it is on, then plays the last one at period 124 (35 us instead of up to 0.6 ms), so the wait is about 1.13 x (old period + the larger of 124 and the new period) plus the safety lines: about 11 lines instead of 20. When the 124 is written late (`OPTM_NOTE_BATCH` writes it after the other stops of the row), the delay is added. Only the very end of a note that is being replaced changes; nothing else Paula plays is different. `DMAoffper` = 449 marks such a stop, so the quick test leaves it to `_DMAWaitOff`.

Two corrections to it, both rare. The delay of the 124 write is now the 17-bit difference of the two beam values, plus one frame when it borrows, and it counts only below 32 lines. The old rule took a 124 written before a later stop of the same tick with a frame end between them, or a beam value read across line 255/256 (see `OPTM_RASTER_TEAR` in 12), for a delay of up to 113 lines, and the wait went to its cap of about 37 lines. And `DMAoffper`/`DMAoffbig` are now cleared at the start of every tick: a tick that stopped a channel without starting one (a MIDI note on tracks 0-3) left them set, and the next tick with a stop waited for them, up to about 37 lines (2.25 x the old period without the fast end).

## 10. Precalculated note table (`OPTM_NOTE_TABLE`)

`_PlayModule` precalculates, for each sample and hybrid instrument, what a note writes: sample start and length, loop start and length. A note then does a few table reads instead of the instrument address, stereo, repeat/replen and flags work: about 0.7 lines less per sample note and 1 line per hybrid note. Stereo and multi-octave samples, sample offset (19), MIDI and tracks 4 and up use the normal code. The table takes 1008 bytes. If instruments are changed at run time, call `_PlayModule` again.

## 11. Row tick (`OPTM_ROW_CURSOR`, `OPTM_RDTRK_FAST`, `OPTM_PREFX_FAST`)

- **`OPTM_ROW_CURSOR`:** `AdvSngPtr` already computes the next row's address for the hold check. It is kept, keyed by block and line, so the next row tick needs no `GetBlockAddr`, `StoreBlockDims` or `MULU`. Inside a block the next line is row + stride. Command pages come from the page table stored per block. MMD1/MMD2 only.
- **`OPTM_RDTRK_FAST`:** hold, decay, finetune and output device of each instrument are packed in a 504-byte table built by `_InitModule`. Reading a note costs one `MOVE.L` and one `MOVE.B` instead of four byte copies.
- **`OPTM_PREFX_FAST`:** `DoPreFXLoop` is unrolled for 4 tracks with fixed offsets, so an empty command slot costs almost nothing. The 0C decimal volume comes from a 128-byte table instead of `MULU #10`.

## 12. Every tick (`OPTM_FAST_DOFX`, `OPTM_VOL_TABLE`, `OPTM_RASTER_INLINE`, `OPTM_RASTER_TEAR`)

- **`OPTM_FAST_DOFX`:** a 4-track `DoFX` path. Hold and fade are tested inline, and `HoldAndFade` is only called when something counts. `UpdatePerVol` is inlined with fixed register addresses. Period and volume adjusts are only cleared when set. The conditions are checked once per row, not every tick. This is the biggest single gain: every effects tick costs about 2 lines less.
- **`OPTM_VOL_TABLE`:** the `MULU trk_trackvol` of every channel on every tick becomes a read from a 512-byte table, built when the module starts.
- **`OPTM_RASTER_INLINE`:** the end of the raster monitor is inlined and DB-relative, so `SHOW_RASTER_USAGE` costs about 60 cycles less per interrupt.
- **`OPTM_RASTER_TEAR`:** `MOVE.L $DFF004` reads VPOSR 4 cycles before VHPOSR. If the beam goes from line 255 to 256, or from 312 to 0, between the two reads, the value is 256 lines off. When that happened at the entry read (312 to 0) or the exit read (255 to 256), the bar showed that frame 57 lines too high (66-80 lines), and PEAK kept it. This happens about 0.4 times a minute on a 68000 and in WinUAE's cycle-exact mode, at a random moment of each play, so about 1 play in 3 showed such a spike in its first minute. The monitor now recognises such a pair on its frame-end path (exit before entry). This costs 0 cycles in the usual case and about 48 on the calls that cross a frame end. Only the monitor changes. The monitor code of the original player has the same problem. A simulator that reads both words at the same cycle does not show it.

All of these give exactly the same audio register writes as the original player; see the next section for how this was checked.

## 13. Notes of a row (`OPTM_NOTE_BATCH`, `OPTM_NOTE_WRAP`, `OPTM_OFFWAIT_FAST`)

With 1-12 the row tick was still where the spikes came from. Two causes were left: each `_PlayNote` stopped its own channel, so with 4 notes the last stop came 3-5 lines into the play phase and the off wait counted from there; and the wait after very low notes (see `OPTM_DMA_FASTEND` in 9).

- **`OPTM_NOTE_BATCH`:** a first pass runs `_PlayNote`'s own tests on the 4 tracks and writes nothing. All the channels it would stop are then stopped with one DMACON write and one time stamp, so the off wait starts earlier. The notes that take the note table's sample path (10) are played inline, with fixed register addresses and no BSR. The others (hybrid, synth, stereo, sample offset, MIDI) go through `_PlayNote`, which skips its own stop. Each channel still gets DMA off before its pointer and length writes. Only rows of 4 tracks; needs 6a and 10. About 1 KB of code.
- **`OPTM_NOTE_WRAP`:** note + transposes to period table offset (the -1, the octave folding and the x2 of `_PlayNote`) with one lookup in a 256-byte table.
- **`OPTM_OFFWAIT_FAST`:** the quick test of 9 also passes when a frame ended since the stop (those went to `_DMAWaitOff`, about 0.8 line), and `_DMAWaitOff`'s period loop is unrolled. The wait times are the same.

## 14. Every tick, again (`OPTM_FX_SKIPDEAD`, `OPTM_FX_ROWOK`, `OPTM_INT_EXIT`, `OPTM_UPV_FAST`, `OPTM_DMA_OLDPER`)

- **`OPTM_FX_SKIPDEAD`:** in the `DoFX` fast path, commands that do nothing on this tick (0C, 19, 08, 09, 0B always; 11, 12, 1A, 1B after the first tick) are skipped with one `BTST` in a 32-bit mask instead of the `ChannelFX` dispatch: about 110 cycles less each.
- **`OPTM_FX_ROWOK`:** on a 4-track row tick, `DoFX` no longer rechecks its fast-path conditions, because the row code has just checked them.
- **`OPTM_INT_EXIT`:** shorter branches to the quick exits, and the raster monitor masks the beam positions only when a frame end was crossed: about 40 cycles per interrupt. The CIA TOD read that picks the frame a call is counted in comes about 24 cycles earlier, so a call that ends just after a frame starts can be counted in the frame before.
- **`OPTM_UPV_FAST`:** with `RELVOL=0`, the `DoFX` fast path copies period and volume memory to memory.
- **`OPTM_DMA_OLDPER`:** when the quick test of 9 finds the channels not off long enough, `_DMAWaitOff` waited 2.25 x the larger of the old and the new periods, because the new period can reach Paula's last word. `DoFX` now stamps the beam before its period writes. If that is later than the stop plus one sample of the old period, the new periods came too late for that, and 2.25 x the old period is enough. 4 bytes.

## 15. Row tick, again (`OPTM_ROW_FAST`, `OPTM_PREFX_MASK`, `OPTM_ADV_FAST`, `OPTM_ROW_PREP`, `OPTM_IREC_STRANS`)

- **`OPTM_ROW_FAST`:** note reading and the page 0 pre-fx in one straight piece of code in `_IntHandler`: fixed offsets from the row address, A6-relative track fields, no `BSR DoPreFXLoop`. 4 tracks, MMD1/2; needs 2, 6a and 11; off with `SKIP_TO_NEXT=1`.
- **`OPTM_PREFX_MASK`:** a 32-bit mask tells which commands have work in `DoPreFX`. The others (01, 02, 04, 0D...: they only act on effects ticks) are no longer dispatched, about 70 cycles less each. 0C and 09 are done inline. The commands still dispatched (03, 0F, 19, 1D...) cost about 50 cycles more. If `DoPreFX`'s command table changes, `PFXMASK` must change with it.
- **`OPTM_ADV_FAST`:** song position tracking and the usual `AdvSngPtr` case (same block, next line, no jump pending) inline.
- **`OPTM_ROW_PREP`** (`HOLD=0`): the first row of a new block costs about 1 line more (`GetBlockAddr`, `MULU`, `StoreBlockDims`). That work now runs on the middle effects tick of the row before. It moves the cost to a quiet tick rather than saving it: the mean goes up about 0.05 line and the worst frames go down 0.4-1 line. It can be turned off alone.
- **`OPTM_IREC_STRANS`:** each instrument's transpose is copied into the unused byte of its record in the 11 table, so reading a note copies one byte less. It is taken when `_PlayModule` runs: if `inst_strans` changes at run time, call `_PlayModule` again (as for 10 and 11).

## 16. DMA start, again (`OPTM_DMA_FEFAST`, `OPTM_DMA_QUICKMAX`, `OPTM_DMA_PUSHMASK`)

After 13-15 the heaviest row ticks left were the ones that end a bass note (9-BIT: blocks 12 and 17-26). Some of them cost 1-1.5 lines more than before 13-15, mostly in the DMA start code.

- **`OPTM_DMA_FEFAST`:** a tick that fast-ended a low note (9) took `_DMAWaitOff`'s exact wait, with a loop over the new periods of all started channels: 0.8-1.9 lines on those ticks. If `DoFX`'s stamp (14e) shows the new periods were written after every stopped channel was on its last byte, they cannot reach Paula. The wait is then 1.133 x (old period + the larger of 124 and the delay of the 124 write), at least 2.25 x 449, plus the safety lines. Otherwise it is the same wait as before, from an unrolled loop. It is never longer than before, and costs about 400 cycles less (150 without the stamp).
- **`OPTM_DMA_QUICKMAX`:** the quick test of 9 first compares the time since the stop with the longest wait it can give (2.25 x 448 + N lines, about 5 lines), using one word compare. By then the stop is usually older than that, so DMA goes on about 45 cycles sooner on most note ticks. A frame end since the stop gets its own test.
- **`OPTM_DMA_PUSHMASK`:** after DMA on, the work done while Paula latches (the `INSTR_TRACKING` clears and the `OPTM_DMA_FASTPUSH` loads) tested the 4 channel bits one by one and loaded all 4 loop pairs, and so did the writes after the poll. A jump table on the started mask now picks straight code for just those channels. Same writes in the same order, same poll: 60-200 cycles less per note tick. About 1.7 KB of code.

## 17. Notes of a row, again (`OPTM_NB_HYBRID`, `OPTM_ROW_PAGE1`, `OPTM_PFX_HOLD`, `OPTM_ROW_ROWOK`, `OPTM_NB_SPTR`, `OPTM_OFFPER_A1`, `OPTM_ROW_FAST3`)

- **`OPTM_NB_HYBRID`** (`SYNTH=1`): the hybrid notes of a batch row (13a) are played inline like its sample notes. Before, they went through `_PlayNote`, which repeated the tests of the first pass. About 230 cycles less per hybrid note, about 0.8 KB.
- **`OPTM_ROW_PAGE1`:** 15a also reads the first extra command page inline: about 130 cycles less per row in blocks with command pages, about 0.5 KB. Pages 2 and up still go through `DoPreFXLoop`.
- **`OPTM_PFX_HOLD`** (`HOLD=1`): pre-fx command 08 is done inline, as 0C and 09 (15b): about 110 cycles less per 08.
- **`OPTM_ROW_ROWOK`:** rows read by 15a tell `DoFX` that its fast path holds, as 14b does for the other row code: about 64 cycles less per row tick.
- **`OPTM_NB_SPTR`**, **`OPTM_OFFPER_A1`:** `trk_synthptr` is cleared only when it is set, and a fast-ended stop in `_PlayNote` no longer saves A1: about 24 cycles each.
- **`OPTM_ROW_FAST3`:** 15a also for blocks of 1-3 tracks (MMD1/2): about 400 cycles less per row of a 2-track block, about 0.85 KB.

## 18. Every tick, once more (`OPTM_FX_LIVE`, `OPTM_ROW_DOFX`, `OPTM_SYNTH_NOA3`, `OPTM_HOLD_INLINE`, `OPTM_SYNTH_TVOL`, `OPTM_HOLD_IDLE`, `OPTM_SYNTH_VOL64`)

- **`OPTM_FX_LIVE`:** the row tick notes which command pages had a `ChannelFX` call, and the effects ticks of that row read only those pages: 0.4-1.2 lines less per effects tick in songs with an extra command page. Rows with 0F or 1F (they can play a note) still scan all pages.
- **`OPTM_ROW_DOFX`:** when 15c advances to the next line of a 4-track block, `DoFX` is entered at its row-tick entry, without rechecking its fast-path conditions. The `HOLD=1` hold check is inline. About 0.25 line less per such row tick.
- **`OPTM_HOLD_INLINE`**, **`OPTM_HOLD_IDLE`** (`HOLD=1`): a hold that is counting down no longer calls `HoldAndFade` every tick (about 95 cycles less per track and tick). Effects ticks test hold and fade only on the tracks that held or faded at the row tick (about 145 cycles less per effects tick when none does).
- **`OPTM_SYNTH_NOA3`**, **`OPTM_SYNTH_TVOL`**, **`OPTM_SYNTH_VOL64`** (`SYNTH=1`), all in the synth handler, which runs every tick for each synth or hybrid track: no A3 save and load (about 40 cycles), the volume taken from a register in `DoFX` (28, `RELVOL=1`), and no `MULU` when the synth or note volume is 64 (about 40).

16-18 give the same audio register writes as before, in the same order; 16 only starts DMA a little sooner, inside the same wait rules.

## Measured results

Raster lines per frame inside `_IntHandler`, whole song `9-BIT_Techno_STRIPPED.med` (MMD2, 122 ticks/s, CIA), on a simulated 7.09 MHz 68000 without bus contention. Not measured on hardware. `SHOW_RASTER_USAGE` itself is included (about 1 line). *p99* is the frame that 99% of frames stay under; *max* is the worst frame of the song.

| Build | Mean | p99 | Max |
|---|---|---|---|
| `OPTM_GLOBAL=0` (original) | 42.0 | 88.7 | 96.0 |
| Optimizations 1-7 | 21.8 | 44.3 | 53.1 |
| Optimizations 1-12 | 14.8 | 29.5 | 38.3 |
| Optimizations 1-15 (current flags) | 14.0 | 28.0 | 35.3 |
| Optimizations 1-18 (current flags) | 12.0 | 24.9 | 31.1 |

The row tick went from 23.6 lines on average to 15.7. Its worst case is a single tick of 33.6 lines, where two very low notes (period 2200) are replaced and Paula needs 19 lines to finish them; the next worst is 26.6. The effects ticks went from 8.2 to 5.6.

With 13-15 the note ticks average 15.1 lines and the other ticks 5.2. The tick with the two very low notes (75.3 s) went from 33.6 to 25.1 lines, its frame from 38.3 to 29.3; the next worst tick is 23.3. The worst frames left (34-35 lines, 66-98 s) hold a row tick and two effects ticks. With `SYNTH=0 RELVOL=0 HOLD=0` the same song goes from 11.9 / 26.0 / 43.4 to 10.9 / 23.1 / 28.0, and its worst tick from 34.7 to 20.9.

With 16-18 the note ticks average 13.9 lines and the other ticks 4.4; the worst tick (75.3 s) is 22.8 lines. As the raster bars show it over 32 start phases, the worst frame is 29.0 lines in the first 62 s (31.2 before 16-18), 30.9 at 62-70 s (34.4) and 30.0 for the rest of the song (36.4); no window got worse in any phase. Heavy ticks (9 lines or more) cost 1.0 line less on average, and none costs more. With `SYNTH=0 RELVOL=0 HOLD=0` the song goes from 11.0 / 23.2 / 28.1 to 9.7 / 21.2 / 25.9.

Before and after 16-18 (mean / p99 / max, current flags): `mammagamma` 5.7 / 16.4 / 19.0 to 5.2 / 15.6 / 18.4, `mammagamma_SPD` 5.5 / 16.2 / 18.9 to 5.0 / 15.5 / 18.6, `octamed_test` 5.8 / 17.2 / 21.6 to 5.1 / 15.6 / 20.3, `playroutine_test` 6.8 / 15.4 / 18.4 to 5.9 / 14.3 / 16.8.

Each group of 13-15 alone, with `SYNTH=0 RELVOL=0 HOLD=0` (9-BIT max frame 43.4 before): 13 gives 40.2, 14 gives 41.3, 15 gives 41.8, `OPTM_DMA_FASTEND` 35.1; `OPTM_DMA_FASTTMO` and `OPTM_DMA_FASTPUSH` lower p99 (26.0 to 25.6) but not the max.

Effect of turning off a single new flag (mean / p99 / max): `OPTM_FAST_DOFX` 20.0 / 36.7 / 50.3, `OPTM_VOL_TABLE` 15.7 / 30.8 / 46.0, `OPTM_ROW_CURSOR` 15.4 / 31.1 / 39.3, `OPTM_DMA_IRQWAIT` 15.1 / 31.0 / 39.4, `OPTM_RASTER_INLINE` 15.0 / 29.7 / 38.5, `OPTM_NOTE_TABLE` 15.0 / 32.5 / 47.2, `OPTM_PREFX_FAST` 15.0 / 30.2 / 39.1, `OPTM_RDTRK_FAST` 14.8 / 30.0 / 45.9, `OPTM_DMA_QUICKOFF` 14.8 / 30.2 / 38.3.

Other songs, before and after 8-12 (mean / max): `mammagamma` 9.5 / 30.5 to 6.2 / 22.0, `octamed_test` 9.6 / 29.9 to 5.9 / 23.0, `playroutine_test` 9.9 / 27.4 to 6.8 / 19.1.

Before and after 13-15 (mean / p99 / max, current flags): `mammagamma` 6.1 / 18.7 / 21.0 to 5.7 / 16.4 / 19.0, `mammagamma_SPD` 5.9 / 18.7 / 20.2 to 5.4 / 16.2 / 18.8, `octamed_test` 5.9 / 17.9 / 23.0 to 5.8 / 17.2 / 21.5, `playroutine_test` 6.7 / 16.6 / 18.9 to 6.7 / 15.3 / 18.3.

Lines per frame lost by turning off one of flags 1-7 (first 90 s, measured before 8-12 existed): `OPTM_BPM_TIMER` 4.8, `OPTM_CACHE_ROW_PTRS` 3.0, `OPTM_SKIP_EMPTY_FX` 2.9, `OPTM_DMA_WAIT` 2.4, `OPTM_UNROLL_TRACKS` 2.0, `OPTM_NO_DIVU` 0.3, the others 0.1 or less.

**How it was checked.** For every tick, the audio register and DMACON writes are compared with the original player (`OPTM_GLOBAL=0`), in the simulator:
- the 5 songs in `med/`, with 31 flag combinations (`PLAYMMD0`, `HOLD`, `RELVOL`, `SYNTH`, VBLANK, each OPTM flag off...);
- about 140 generated test songs, in five flag sets each: note delay and retrigger, hold and fade, jumps and pattern breaks, block delay, tempo changes, `tempo2` 1 and 2, 2-5 command pages, MMD0, stereo, sample offset, transposes, synth commands.

The same register writes are not enough: when they happen matters too. So the simulator also has a model of Paula's channel state machine (after WinUAE's cycle-exact one) and checks that every DMA on really starts the channel, at the address and length set for that note. It runs at 5 CPU speeds, from 1.3 times slower to 10 times faster than a 68000. In the songs in `med/` no note is lost; in the generated songs, only notes after periods no instrument can play (0 or above 4095), which the original loses too. A stopped channel is always idle at least 1 line before it restarts.

13-15 were checked the same way (about 380 runs: the songs in `med/` in 50 flag combinations and 140 generated songs, each with `SYNTH=0 RELVOL=0 HOLD=0` and with `SYNTH=1 RELVOL=1 HOLD=1`; no check got worse than with 1-12). Also: with all their flags at 0 the build is byte-identical to the previous version (12 configurations), it builds in 84 flag combinations, and over the whole of `9-BIT_Techno_STRIPPED.med` every note's channel takes the same loop as in the original. Apart from `OPTM_DMA_FASTEND` (see 9), the register writes are the same; only their order between channels within a tick changes.

16-18 were checked the same way: each group was written and checked on its own by one agent and checked again by another, then the three were merged and checked together. With their 17 flags at 0 the build is byte-identical to the previous version, in 141 flag combinations; every combination also builds with them on. The audio register writes are the same as before in 92 of 94 song/flag runs. The other two are `mg_all`, a generated song whose notes read past the period table, where only the garbage values move with the code. In the 380 runs against the original no check got worse: the 5 loop checks that changed differ only in the first word, as described above, and one lost note with `OPTM_DMA_WAIT=0` at 10 times the CPU speed is lost by the original player too.

**Tried, not used.** Precalculating the next row during a quiet effects tick, in a frame that has no row tick. On the earlier version it lowered the worst frame from 53.1 to 47.5 lines, but it raised the mean by 2 lines and needed about 2 KB of code duplicating the row reading. Flags 9-12 gave more without those costs.

Studied again after 13-15: decoding the next row on an effects tick and only copying it at the row tick could take a 4-note row tick of `mammagamma` from about 15 to about 10.5 lines, because the copy into the track data (about 3.7 lines) is the floor. It needs a second implementation of the row code (about 2 KB) and fallbacks for 03, FFD, synth and hybrid notes and for blocks of other than 4 tracks, so it is not done. Writing the loop pointers at the next interrupt instead of after the poll gave 0.06 line less on the top 1% of frames but 0.1 line more on the mean, and was dropped.

## Bugs found along the way

- **Raster bar spikes of 66-80 lines at random moments** (fixed, `OPTM_RASTER_TEAR`, see 12): one of the beam reads of the monitor was taken across line 255/256 or 312/0. Also in the original monitor code.
- **A stop record kept after a MIDI note** (fixed, see 9): the next stop waited for that old period too.
- **Blocks with more than `MAX_NUMTRACKS` tracks** (fixed): the loops ran over `numtracks`, past the end of `trackdataptrs`. With 5 tracks the "track struct" was at address 5, so the player wrote over the CPU exception vectors, and a 68000 stops with an address error. Now only the first `MAX_NUMTRACKS` tracks are played. Commands on the other tracks are ignored, including tempo and jumps.
- **6a repeated notes** (fixed): the unrolled loops always read 4 tracks, so in a block with 2 tracks channels 2 and 3 played the next row. They are now used only when there are 4 tracks to play.
- **Lost or wrong notes on a 68000** (fixed): `OPTM_DMA_IRQWAIT` cleared the interrupt requests before DMA on, so a pending loop end could end the wait too early. The loop pointer then replaced the sample start, and the note played from the wrong address (54 of 3401 notes in `9-BIT_Techno_STRIPPED.med`). The first wait was also a fixed 2 lines, too short for low notes (6 notes lost). WinUAE does not show this with a 68020 or higher, because its workarounds for fast CPUs hide it (`usehacks()` in `audio.cpp`).
- **Silent first tick after loading** (fixed, also in the original player): `TTMPVOLOFFS` was 102, but `trk_tempvol` is at offset 101. Its start value `$ff` (no temporary volume) went into `trk_vibrAdjust` instead, so the first tick played at volume 0 with the period 256 too low, and notes on the first row were heard about 18 ms late. `proplayer.a` still has the old value.
- **Retrigger countdown** (fixed): with `OPTM_NO_DIVU`, two 1F commands on two command pages of the same track shared one countdown, so the retrigger came at different ticks than in the original. The countdown also reused the MIDI note byte of the track. 1F is back to `DIVU`.
- **Jump past the end of a shorter block** (fixed): after `1Dxx` to a line beyond the end of the next block, `OPTM_CACHE_ROW_PTRS` read the commands of the last line, but the original reads those of the line given (the notes come from the last line in both).
- **Tracks 4 and up with `CHECK=0`** (fixed, also in the original): with `MAX_NUMTRACKS` above 4, those tracks have a short data block and no Paula channel, but their notes, holds and 03 portamentos ran the channel code. It wrote past the block (over `trackdataptrs`, and through a 0 channel address into low memory) and set DMACON bits 4-7. The track guards of `CHECK` are now always on when `MAX_NUMTRACKS` is above 4; with 4 nothing changes.
- **Lost note after FFF on a synth sound** (fixed): FFF stops a synth sound, and Paula ends it at the synth's own period. When a note in the same row restarts the channel, its stop recorded only the period of the last sample note, so the wait before DMA on could be too short and the note was lost. This was seen in the simulator at 10 times the CPU speed; the faster code of 16-18 made it more likely. FFF now records the synth's period too.
- **Also in the original:** out-of-range finetunes and extreme transposes read past the period tables. The optimized player behaves the same in those cases.

- **Period clamp never applies** (`:790-792`): in `synth_start`, `MOVEQ #113,D1` should be `MOVEQ #113,D5`. As written, synth periods below 113 go straight to the hardware.
- **`SKIP_TO_NEXT` aborts the loop** (`:1194`): `BRA.S DoPreFX` returns from the whole `DoPreFXLoop`, so the remaining tracks and pages are skipped and `trk_fxtype` is never set. This only matters when `SKIP_TO_NEXT` is enabled.

## Suggested order

1. Fix #1 first: by far the biggest gain on a plain 68000.
2. Then #2, #3 and #4: each saves a few hundred cycles per tick.
3. Then the rest.

Implement them one at a time, so each change can be tested by ear in isolation.
