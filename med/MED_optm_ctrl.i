; MED_optm_ctrl.i: speed optimization switches (OPTM_*) of MED_PlayRoutine.i
; for a plain 68000, see OPTIMIZINGS.MD. Included by med_feature_control.i.

OPTM_GLOBAL	EQU	1	; Master switch: 0 = all OPTM_ off | 1 = use values below
; Speed optimizations for plain 68000, see OPTIMIZINGS.MD for details.
; Every OPTM_ flag below is multiplied by OPTM_GLOBAL, so 0 = all
; optimizations off (original code), 1 = each flag uses its own value.
; Set a single flag's value to 0 to exclude only that one.

OPTM_DMA_WAIT	EQU	OPTM_GLOBAL*1	; 1. DMA wait mode: 0 = original | 1 = raster lines | 2 = split
OPTM_DMA_WAIT_LINES	EQU	1		; Safety lines (1-100) added to the waits below, 1 is enough
					; _Wait1line/_StartDMA, by far the biggest cost. The original loop counts
					; beam position changes, not time: on 68000 ~27 lines busy-waited (SYNTH=1)
					; on every tick where a note triggers, under 1 line on fast CPUs (maybe the
					; cause of the README Vampire pitch bug).
					; 0 = original busy-wait
					; 1 = wait in rasterlines (VHPOSR), same time on every CPU
					; 2 = no second wait: DMA on at end of tick N, loop ptr/len written at tick
					;	N+1 (a one-shot sample shorter than one tick may replay its start once)
					; In modes 1/2 the first wait is timed from the DMA stop, so the processing
					; done since then overlaps it. Its length depends on the period of the
					; stopped notes: Paula first plays the current word (2 sample periods,
					; ~2 lines for a high note, ~7 for a low one) and a channel started
					; before that does not restart, the note is lost.
OPTM_DMA_IRQWAIT	EQU	OPTM_GLOBAL*1	; 9. Mode 1: 2nd wait polls Paula's AUDx int. requests (INTREQR) instead of lines
					; Paula raises AUDx in INTREQ when it has copied AUDxLC/LEN after DMA on
					; (HRM, audio interrupts; INTENA not needed): the bits of the restarted
					; channels are cleared just AFTER DMA on (it also raises an old, still
					; pending loop end), then polled. ~0.5 line instead of 1-2 lines. Timeout
					; = the fixed wait (an audio int. handler could clear the bits).
					; No effect with OPTM_DMA_WAIT 0 or 2.
					; Set 0 if your program uses audio interrupts (INTENA AUD0-3).
OPTM_DMA_QUICKOFF	EQU	OPTM_GLOBAL*1	; 9. Mode 1: quick inline test of the 1st wait (DMA off time)
					; One SUB.L of the two VPOSR:VHPOSR values tells if the channels stopped
					; long enough ago (the usual case), else the exact wait in _DMAWaitOff.
OPTM_DMA_FASTEND	EQU	OPTM_GLOBAL*1	; 9. Modes 1/2: a low note stopped for a new note ends its last word fast
					; After DMA off Paula plays the current word (2 samples) to its end: with
					; a low note (period 2200: ~10 lines per sample) the first wait was up to
					; 2 old periods, ~20 lines. At the stop of a channel playing a period
					; above 448 its AUDxPER is set to 124: Paula ends the sample it is on and
					; the 2nd one lasts 124, so the wait is old + new period (~11 lines;
					; + the delay of that write when it comes late, as in OPTM_NOTE_BATCH).
					; Only the tail of the old note changes: its last sample lasts 35 us
					; instead of up to 0.6 ms. One more AUDxPER write per such stop.
OPTM_DMA_FASTTMO	EQU	OPTM_GLOBAL*1	; 9. IRQWAIT: poll timeout as soon as the audio DMA slots are past
					; If the INTREQ clear after DMA on comes just after Paula's copy (it
					; erases the request: ~10% of note ticks) or a channel was not idle,
					; the IRQWAIT poll never sees the request and waits for its timeout of
					; N+1 line changes (1-2 lines). Paula copies at the channel's first
					; audio DMA slot (hpos $0D-$13) after DMA on, so the timeout now ends
					; when the beam is past those slots after N line changes: ~0.8 line
					; less on those ticks. Same writes. No effect with OPTM_DMA_WAIT 0/2
					; or IRQWAIT 0.
OPTM_DMA_FASTPUSH	EQU	OPTM_GLOBAL*1	; 9. IRQWAIT: loop ptr/len loaded while Paula latches
					; The loop ptr/len of the 4 channels go into registers before the poll
					; (Paula takes 0-1 line to copy after DMA on and the CPU only waits),
					; so after the poll only the writes are left: ~0.3 line less on 4-note
					; ticks (the row ticks that make the spikes). With 1-3 notes it gains
					; when the poll waits (usual) and costs up to ~120 cycles when Paula
					; had already copied. Same writes, same order. No effect with
					; OPTM_DMA_WAIT 0/2 or IRQWAIT 0.

OPTM_CACHE_ROW_PTRS	EQU	OPTM_GLOBAL*1	; 2. Compute once per row what only changes once per row
					; DoFX calls GetBlockAddr/StoreBlockDims/GetCmdPointer (with MULU) on every
					; tick: cache cmd pointers per row (~250-350 cycles/tick). DoPreFXLoop
					; reuses the note pointer from GetNoteDataAddr (page 0 cmd = note+2).
					; Up to 3 extra command pages are cached too.
					; (MULU by numtracks is kept: with 4 tracks it is already ~40 cycles.)

OPTM_NO_DIVU	EQU	OPTM_GLOBAL*1	; 3. Remove DIVU (~140 cycles) from per-tick effects
					; Arpeggio DIVU #3 -> modulo-3 table, triplets FF4/FF5 -> tempo2/3 from
					; a division table. (Retrigger 1F keeps its DIVU: it is rare, and a
					; countdown is not exact with 1F on two command pages of one track.)

OPTM_SKIP_EMPTY_FX	EQU	OPTM_GLOBAL*1	; 4. Skip empty effect slots before dispatching ChannelFX
					; An empty slot costs ~80 cycles (~320/tick for 4 tracks): test trk_fxtype
					; and cmd+data first, drop the redundant BGT.S in DoFX. With PLAYMMD0=0
					; an empty slot is skipped with a single word test.

OPTM_INT_ENTRY	EQU	OPTM_GLOBAL*1	; 5. Interrupt entry/exit
					; Do the early-exit checks (bpm counter, no module, stopped) before MOVEM.
					; With exec (VBLANK/CIAB=1) D0/D1/A0/A1/A5/A6 are scratch: save only
					; D2-D7/A2-A4 (~32 cycles). Full save kept when _IntHandler is called
					; directly (VBLANK=0 and CIAB=0), which also avoids exec dispatch overhead.

					; 6. Smaller savings, worth having when combined.
OPTM_UNROLL_TRACKS	EQU	OPTM_GLOBAL*1	; 6a. Unroll the 4-track loops
					;	Fixed T03SZ step instead of (A1)+ and CMP.W numtracks-DB(A6),D7
					;	(~20-30 cycles/iteration); inline the four BSR .pushnewvals in
					;	_StartDMA. Used for blocks with 4 or more tracks (only the first 4
					;	are played), blocks with less than 4 use the normal loops.
OPTM_DB_RELATIVE	EQU	OPTM_GLOBAL*1	; 6b. xxx-DB(A6) instead of absolute long
					;	For MED_SONG_POS, MED_BLOCK_LINE, MED_STEPSEQ_POS, MED_START_POS,
					;	MED_TRK_0_INST, MED_TRK_0_COUNT (~4 cycles each).
OPTM_INSTR_TRACKING	EQU	OPTM_GLOBAL*1	; 6c. Faster instrument tracking (normal loops only)
					;	MOVE.L instead of single-register MOVEM, and MOVE.B D3,(A2) /
					;	MOVE.B D0,1(A2) instead of (A2)+ ... SUBQ #1,A2. 6a writes directly.
OPTM_NOTE_LOOP_REGS	EQU	OPTM_GLOBAL*1	; 6d. No A1 push/pop per note played (normal loops only)
					;	Keeps the table pointer in D6 (when IFFMOCT=0). 6a needs no pointer.
OPTM_UPDATEPERVOL	EQU	OPTM_GLOBAL*1	; 6e. UpdatePerVol: drop the MOVEQ #0,D0
					;	Only a byte is written (kept when RELVOL=1, the MULU needs it).
OPTM_MUL_TABLES	EQU	OPTM_GLOBAL*1	; 6f. NOT IMPLEMENTED: lookups instead of MULU/MULS
					;	Synth volume and vibrato/tremolo multipliers are small (MULU/MULS
					;	~40-50 cycles) and computing a table index costs about the same, so
					;	a 4-16 KB table would gain nothing.
OPTM_FIXED_FORMAT	EQU	OPTM_GLOBAL*0	; 6g. 0 = detect format at runtime | 1 = MMD0/MMD1 only | 2 = MMD2 only
					;	The CMP.B #'2',3(A2) checks become compile-time.

OPTM_BPM_TIMER	EQU	OPTM_GLOBAL*1	; 7. One CIA interrupt per tick in BPM mode (CIAB=1)
					; In BPM mode the timer ran 4x too fast and bpmcounter threw away 3 ints
					; out of 4. The cost of those (plus exec's dispatch) is gone, the tempo is
					; the same. Below tempo*LPB = 110 the period doesn't fit the 16 bit timer:
					; 4 ints per tick are used as before. No effect in SPD (non BPM) mode.
OPTM_FAST_DOFX	EQU	OPTM_GLOBAL*1	; 12. DoFX fast path for 4 tracks, every tick (needs 6a and 2)
					; Hold/fade tested inline (HoldAndFade only called when a hold counts
					; or a fade runs), UpdatePerVol inlined with fixed register addresses,
					; period/vol adjusts cleared only when set, ST tempvol only when not
					; $FF, no dead trk_fxtype tests (HOLD=1). The conditions (4 tracks,
					; page 0 cached) are checked only on row ticks and after _PlayModule
					; (dofx_dirty); else the old loops run. Same register writes.
OPTM_VOL_TABLE	EQU	OPTM_GLOBAL*1	; 12. RELVOL: track volume from a 512 byte table instead of MULU
					; Built by _InitModule from trk_trackvol (vol 0-127, tracks 0-3).
					; Used by OPTM_FAST_DOFX; volumes 128-255 still use MULU.
OPTM_RASTER_INLINE	EQU	OPTM_GLOBAL*1	; 12. SHOW_RASTER_USAGE: monitor end inlined, DB-relative
					; Same computation and window (entry to exit read; the entry MOVE is
					; 4 cycles shorter), DB-relative, no BSR/RTS: ~60 cycles less per int.
OPTM_RASTER_TEAR	EQU	OPTM_GLOBAL*1	; 12. SHOW_RASTER_USAGE: a torn VPOSR/VHPOSR read adds no 57 lines
					; MOVE.L $DFF004 reads VPOSR before VHPOSR: across line 255->256 or
					; 312->0 the pair is 256 lines off, and the bar showed one frame
					; 57 lines too high (~0.4 per minute on a 68000). 0 cycles, except
					; ~48 on calls that cross the frame end. Monitor only.
OPTM_ROW_CURSOR	EQU	OPTM_GLOBAL*1	; 11. Row pointer computed once, block dims stored once per block
					; AdvSngPtr already computes the next row address (hold check): keep it
					; (+ block:line key) and the next row tick skips GetNoteDataAddr's
					; GetBlockAddr/StoreBlockDims/MULU. Same block, next line: row + stride
					; (no MULU). Hold check unrolled for 4 tracks. Extra command pages: from
					; the page table kept by StoreBlockDims (no GetBlockAddr/GetCmdPointer).
					; MMD1/MMD2 only (MMD0 blocks use the original code).
OPTM_RDTRK_FAST	EQU	OPTM_GLOBAL*1	; 11. Faster note reading (unrolled 4-track code, OPTM_UNROLL_TRACKS)
					; hold/decay/finetune/outputdev of each instrument packed in a 504 byte
					; table built by _InitModule: one MOVE.L + one MOVE.B instead of four
					; byte copies; soffset/miscflags/currnote written with one MOVE.L.
OPTM_PREFX_FAST	EQU	OPTM_GLOBAL*1	; 11. Cheaper DoPreFXLoop (unrolled 4-track code)
					; Empty command slots: no LEA/ADDA, fixed offsets per page type, track
					; count checked once; DoPreFX sets trk_fxtype itself (no OR per call);
					; volume 0C decimal from a 128 byte table instead of MULU #10.
OPTM_NOTE_TABLE	EQU	OPTM_GLOBAL*1	; 10. _PlayNote: per-instrument precalculated note table
					; _PlayModule precalculates for each sample and hybrid instrument what a
					; note writes (ac_ptr/ac_len, loop ptr/len): a note does a few table reads
					; instead of the address, stereo, repeat/replen and flags work (~0.7 lines
					; per sample note, ~1 line per hybrid note). Synth notes also skip the
					; type checks and handleSynthnote's clears are done with long writes.
					; Stereo, multi-octave, sample offset (cmd 19), MIDI notes and
					; tracks >= 4 use the normal code. Memory: 1008 bytes (63 * 16) at DB.
					; VOL_TABLE, RDTRK_FAST and NOTE_TABLE build tables when a module starts:
					; if instruments, samples or track volumes change at run time, call
					; _PlayModule again.
OPTM_NOTE_BATCH	EQU	OPTM_GLOBAL*1	; 13a. Row notes: all channels stopped at once (only with 6a and 10)
					; Before the notes of a row (4 tracks) are played, the same tests as
					; _PlayNote find which channels it would stop. They are stopped with ONE
					; DMACON write, one time stamp and one longest old period, so the off
					; wait in _StartDMA starts earlier (up to ~4 lines less for rows with
					; long old periods or slow notes). Notes taking the NOTE_TABLE sample
					; path are then played inline (fixed register addresses, no BSR/RTS,
					; transposes from the track); the others (hybrid, synth, stereo, offset,
					; MIDI...) use _PlayNote, which skips its own stop. Every channel still
					; gets its DMA off before its ptr/len writes. Memory: ~1 KB of code.
					; Without 6a or 10 (or with a song of other than 4 tracks) the
					; notes are played by the old code.
OPTM_NOTE_WRAP	EQU	OPTM_GLOBAL*1	; 13b. OPTM_NOTE_BATCH: note range check from a 256 byte table
					; note + transposes -> period table offset (the -1, octave up/down
					; and *2 of _PlayNote) with one lookup. No effect without 13a.
OPTM_OFFWAIT_FAST	EQU	OPTM_GLOBAL*1	; 13c. Cheaper checks of the DMA off wait (DMA wait modes 1/2)
					; Mode 1 with 9.: the quick test also passes when the frame ended since
					; the stop (it sent those to _DMAWaitOff, ~0.8 line). _DMAWaitOff's
					; period loop is unrolled for 4 channels (~100 cycles; the loop is kept
					; for tracks >= 4 when MAX_NUMTRACKS > 4). Same wait times.
OPTM_FX_SKIPDEAD	EQU	OPTM_GLOBAL*1	; 14a. DoFX fast path: no ChannelFX call for commands that do nothing
					; on this tick (0C, 19, 08, 09, 0B... always; 11/12/1A/1B after the
					; first tick; slides on the first tick of FLAG_STSLIDE songs): one
					; BTST in a 32 bit mask instead of the dispatch, ~110 cycles less per
					; such command, ~30 cycles more per tick (~70 on a row tick) to pick
					; the mask. Needs 12. and 4. (SKIP_EMPTY_FX), MMD1/2 only (no effect
					; with PLAYMMD0=1).
OPTM_FX_ROWOK	EQU	OPTM_GLOBAL*1	; 14b. Row tick with 4 tracks: DoFX trusts its fast path conditions
					; The 4-track row code has checked the track count and DoPreFXLoop has
					; just cached this row: no recheck (~55 cycles per row tick). Needs 12.
					; and 11. (PREFX_FAST).
OPTM_INT_EXIT	EQU	OPTM_GLOBAL*1	; 14c. Cheaper interrupt entry/exit (~40 cycles per interrupt)
					; Short branches to the quick exits (5.), DMAonmsk cleared from a
					; register, and the raster monitor end (12.) masks the two beam
					; positions only when the frame end was crossed. Same window (entry to
					; exit beam read) and lines per call; the CIA TOD read that picks the
					; frame a call is added to comes ~24 cycles earlier, so a call that ends
					; that close after a frame start is added to the frame before (the
					; MED_RASTER_* of those two frames differ, AVG for some calls after).
OPTM_UPV_FAST	EQU	OPTM_GLOBAL*1	; 14d. RELVOL=0: DoFX fast path writes period/volume memory to memory
					; (adjusts and tempvol out of line), same writes, ~8 cycles per track.
OPTM_DMA_OLDPER	EQU	OPTM_GLOBAL*1	; 14e. DMA-off wait: old period only when the new periods came late
					; After DMA off Paula ends the byte it plays and the next one, whose
					; period is the new one if it was written during that byte. The quick
					; test (9.) waits 2.25 * old period (up to 448); when it is reached too
					; early, _DMAWaitOff waits 2.25 * max(old, NEW period): a cheaper tick
					; could wait some lines LONGER. Now the DoFX fast path stamps the beam
					; before its period writes on ticks with a stop (68 cycles, 22 on the
					; others): if that is later than the last stop + the old period (+
					; vibrato), the old period alone sets the wait, for any period. Else
					; (stamp too early, DoFX slow path, frame end crossed) as before.
					; Memory: 4 bytes. Needs 12. and mode 1 with IRQWAIT (9.).
OPTM_ROW_FAST	EQU	OPTM_GLOBAL*1	; 15a. Row tick fast path (4 tracks, MMD1/2)
					; Note reading and page 0 pre-fx in one straight piece of code in
					; _IntHandler: fixed offsets from the row address (no pointer steps),
					; A6-relative track fields (no LEA per track), no BSR DoPreFXLoop
					; and no reload of the row address. Rows past the block end (1Dxx
					; into a shorter block) and MMD0 use the code above.
					; Needs 2, 6a and 11 (PREFX_FAST, ROW_CURSOR, RDTRK_FAST); off with
					; SKIP_TO_NEXT=1.
OPTM_PREFX_MASK	EQU	OPTM_GLOBAL*1	; 15b. Pre-fx: skip commands DoPreFX does nothing for, 0C and 09 inline
					; A 32 bit mask (1 bit per command) tells which commands have work in
					; DoPreFX: the others (01/02/0D/04...: effect ticks only) are no
					; longer dispatched (~70 cycles less each). 0C (volume, data < $80)
					; and 09 (ticks per line) are done inline (~60 and ~25 cycles less).
					; The commands still dispatched (03, 0F, 19, 1D...) pay the tests:
					; ~50 cycles more each (~70 in the 15a path, 0F ~110 there).
					; Used for all command pages of the 4-track pre-fx code (11, 15a).
					; Needs 2, 6a and 11 (PREFX_FAST); off with SKIP_TO_NEXT=1.
OPTM_ADV_FAST	EQU	OPTM_GLOBAL*1	; 15c. Song position tracking + AdvSngPtr: inline fast path
					; Same block, next line, no Bxx/F00/1Dxx/16xx pending (one TST.L, as
					; nextblockline is moved next to nextblock): the line advance, row
					; cursor (11) and tracking stores are done inline, no BSR. Else the
					; original AdvSngPtr code runs. (HOLD=1: 11's hold check is called.)
					; Needs 11 (ROW_CURSOR).
OPTM_ROW_PREP	EQU	OPTM_GLOBAL*1	; 15d. HOLD=0: prepare the first row of a new block on an effect tick
					; After a block change (or a line jump) the next row tick computed the
					; row address (GetBlockAddr, MULU, StoreBlockDims), ~1 line on the
					; first row of every block, usually a busy one. That is now done on
					; the middle effect tick of the row before (as the HOLD=1 code does
					; on the row tick, for its hold check): it moves ~1 line from the
					; row tick to the effect tick farthest from both row ticks. Costs
					; ~22 cycles per effect tick. Needs 11 (ROW_CURSOR), MMD1/2 only.
OPTM_IREC_STRANS	EQU	OPTM_GLOBAL*1	; 15e. Note reading: instrument transpose from the RDTRK_FAST table
					; _PlayModule copies each instrument's transpose (of the module it
					; plays) into its record of the RDTRK_FAST (11) table, in the unused
					; byte: the MOVE.L writes it too, one byte copy less per instrument
					; number read (~20 cycles). No extra memory. Needs 11 (RDTRK_FAST).
					; The transposes are taken when _PlayModule starts: if inst_strans
					; changes at run time, call _PlayModule again (as for 10 and 11), else
					; 4-track rows use the old transpose for 03 and FFD (the note itself
					; uses the new one).
OPTM_DMA_FEFAST	EQU	OPTM_GLOBAL*1	; 16a. Cheaper fast-end wait (9.): no new periods when DoFX wrote them late
					; A tick that fast-ended a low note (FASTEND) took _DMAWaitOff's exact
					; wait: a loop over the new periods of all started channels, ~0.8-1.9
					; lines on the busy row ticks that end a bass note. If DoFX's stamp
					; of its period writes (14e) is later than the last stop + the wait
					; without them, each stopped channel was on its last byte by then, at
					; 124 or its old period: no new period counts, the wait is 1.133 *
					; (old + max(124, delay of the 124 write)), at least 2.25 * 449, + N
					; lines (same formula, never longer). Else (no stamp, stamp too early)
					; the same wait as before, from an unrolled track loop and one SUB
					; for the delay. The wait is mostly over by then: one word compare
					; first. ~400 cycles less (stamp late enough), ~150 else. Needs 9.
					; (IRQWAIT, QUICKOFF, FASTEND) and 14e.
OPTM_DMA_QUICKMAX	EQU	OPTM_GLOBAL*1	; 16b. Quick test (9.) against its longest wait first: DMA on ~45 cycles sooner
					; The quick test (stopped periods <= 448) tested the beam difference
					; for >= 256 lines / frame end, then computed 2.25 * period + N lines.
					; By then the stop is ~5 lines or more old (notes read, DoFX), as much
					; as the longest such wait (2.25 * 448 + N lines, 4.94 lines for N =
					; 1): one compare of the low word with that constant first (a frame
					; end or torn read gives >= 199 lines or less than the real time),
					; else (~3%: frame end since the stop) a test for that, then the
					; exact test as before (~100 cycles less there, else ~110 more). OR
					; for BSET at DMA on. 46 cycles less before DMA on on most note
					; ticks, same writes, same order. Needs 9. (IRQWAIT, QUICKOFF,
					; FASTEND).
OPTM_DMA_PUSHMASK	EQU	OPTM_GLOBAL*1	; 16c. IRQWAIT + FASTPUSH: the latch wait code picked by the channel mask
					; After DMA on, the work while Paula latches (INSTR_TRACKING clears,
					; FASTPUSH loads) and the loop ptr/len writes after it tested the 4
					; channel bits one by one, and FASTPUSH loaded all 4 pairs. Now one
					; jump table (16 entries) selects a piece of straight code for the
					; started channels: their clears and loads only, the synth tests
					; (loop ptr 0) before the poll, after it only their writes. Same
					; writes, same order, same poll. ~60-200 cycles less per note tick
					; (~60-120 after the latch). Memory: ~1.7 KB of code. Needs 9.
					; (IRQWAIT, FASTPUSH).
OPTM_NB_HYBRID	EQU	OPTM_GLOBAL*1	; 17a. OPTM_NOTE_BATCH: hybrid notes played inline (SYNTH=1)
					; A hybrid note of the NOTE_TABLE (10) was stopped by the batch,
					; then played by _PlayNote in pass 3, which tested again what pass 1
					; already knew (note, fx type, table guard, transposes, stop). Now
					; pass 3 plays it inline: the same writes as .pnt_hyb, fixed
					; addresses, no BSR/RTS (~230 cycles less per hybrid note).
					; Transposes from the track, as 13a: if inst_strans changes at run
					; time, call _PlayModule again. Memory: ~0.8 KB of code.
					; No effect without 13a or with SYNTH=0.
OPTM_ROW_PAGE1	EQU	OPTM_GLOBAL*1	; 17b. ROW_FAST (15a): the first extra command page inline
					; Page 1 is read in _IntHandler with fixed offsets: no BSR
					; DoPreFXLoop, no page loop, its row offset and DoFX cache entry
					; computed directly (~130 cycles less per row of a block with
					; command pages). Pages 2.. still go through DoPreFXLoop.
					; Memory: ~0.5 KB of code. Needs 15a and 15b.
OPTM_PFX_HOLD	EQU	OPTM_GLOBAL*1	; 17c. HOLD=1: pre-fx command 08 (hold/decay) done inline (15b)
					; As 0C and 09: no DoPreFX dispatch (~110 cycles less per 08).
					; 09 costs the same, 0B-1F ~10 cycles more, 03 ~26.
					; Needs 15b. No effect with HOLD=0 (08 has no pre-fx work).
OPTM_ROW_ROWOK	EQU	OPTM_GLOBAL*1	; 17d. ROW_FAST (15a) rows: DoFX trusts its fast path (as 14b)
					; The 15a row code checked the track count and filled the DoFX
					; cache for this row, as DoPreFXLoop does for 14b: DoFX skips its
					; recheck (~64 cycles less per row tick). Needs 15a and 14b.
OPTM_NB_SPTR	EQU	OPTM_GLOBAL*1	; 17e. NOTE_BATCH (13a): trk_synthptr cleared only when set
					; A sample note of pass 2 cleared trk_synthptr (24 cycles), which
					; its old period test has just read: cleared there when not 0.
					; Same memory. SYNTH=1, DMA wait modes 1/2.
OPTM_OFFPER_A1	EQU	OPTM_GLOBAL*1	; 17f. FASTEND (9.) stop in _PlayNote: A1 not saved
					; _PlayNote reloads A1 after every stop, so the AUDxPER = 124
					; write of a low note needs no push/pop (~24 cycles less per
					; fast-ended stop, 2-track blocks and rows outside the batch).
OPTM_ROW_FAST3	EQU	OPTM_GLOBAL*1	; 17g. ROW_FAST (15a) also for blocks of 1-3 tracks (MMD1/2)
					; Their rows took the generic loops (notes, DoPreFXLoop, play):
					; now the 15a code, with a track count test after tracks 0 and
					; 1 (~400 cycles less per row of a 2-track block). Pages 1..
					; still through DoPreFXLoop. Memory: ~0.85 KB of code.
					; Needs 15a and 15b.
OPTM_FX_LIVE	EQU	OPTM_GLOBAL*1	; 18a. DoFX fast path: effect ticks scan only the command pages with work
					; The row tick (or the first DoFX of a module) notes which command
					; pages had a ChannelFX call: on the effect ticks of that row the
					; pages without one are not read at all (most rows: no command left
					; after tick 0, or only on page 0), ~0.4-1.2 line less per effect
					; tick in songs with an extra command page; ~16 cycles more per
					; ChannelFX call on the row tick. Rows with 0F/1F (they can play a
					; note) and pages not cached scan all pages as before; FLAG_STSLIDE
					; songs (slides skipped on tick 0) learn on the first effect tick.
					; Needs 14a (FX_SKIPDEAD).
OPTM_ROW_DOFX	EQU	OPTM_GLOBAL*1	; 18b. Row tick of 4 tracks: hold check inline, DoFX entered directly
					; When ADV_FAST (15c) advances to the next line of a 4-track block,
					; DoFX's fast path is known to hold: it is entered at its row tick
					; entry (no recheck of 4 tracks and cache key, no counter-based mask
					; pick) and HOLD=1's 4-track hold check is inline (no BSR/RTS):
					; ~0.25 line less per such row tick. Same writes. Needs 12 and 15c.
OPTM_SYNTH_NOA3	EQU	OPTM_GLOBAL*1	; 18c. SYNTH: the synth handler (every tick, per synth/hybrid track) no
					; longer saves A3 and loads the channel address into it: only a
					; waveform change needs that address (A2 is borrowed there). ~40
					; cycles less per synth track and tick, same writes.
OPTM_HOLD_INLINE	EQU	OPTM_GLOBAL*1	; 18d. HOLD=1: DoFX fast path counts a hold down inline
					; A track whose hold counts (after each note of an instrument with
					; hold) called HoldAndFade on every tick: now only when the hold
					; ends (decay) or a fade runs. ~95 cycles less per such track and
					; tick. Needs 12.
OPTM_SYNTH_TVOL	EQU	OPTM_GLOBAL*1	; 18e. SYNTH, RELVOL=1: the DoFX fast path takes a synth track's
					; volume (trk_tempvol, just set by the synth handler) from a
					; register: no reload, compare and test. ~28 cycles less per
					; synth track and tick. Needs 12.
OPTM_HOLD_IDLE	EQU	OPTM_GLOBAL*1	; 18f. HOLD=1: effect ticks test hold/fade only on the tracks that
					; held or faded at the row tick (a hold starts only with a
					; note): ~145 cycles less per effect tick when none does, ~24
					; per idle track else; ~12 more per such track on the row tick.
					; Needs 18a and 18d.
OPTM_SYNTH_VOL64	EQU	OPTM_GLOBAL*1	; 18g. SYNTH: the synth handler's volume (synth volume * note volume
					; / 64, every tick) skips the MULU when one of them is 64 (full
					; volume, the usual case): ~40 cycles less per synth track and
					; tick (synth volume 64), ~10-20 (note volume 64), ~34 more if
					; neither is 64. Same result.
