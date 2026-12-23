;****** Feature control ******
; The less features you include, the faster and shorter the play-routine  will be.

AUDDEV		EQU	0	;1 = allocate channels using audio.device
SYNTH		EQU	0	;1 = include synth-sound handler
CHECK		EQU	0	;1 = do range checkings (track, sample in mem etc.)
RELVOL		EQU	0	;1 = include relative volume handling code
IFFMOCT		EQU	0	;1 = play IFF multi-octave samples/ExtSamples correctly
HOLD		EQU	0	;1 = handle hold/decay
PLAYMMD0 		EQU	0	;1 = play old MMD0 modules

; #### KONEY ####
MED_PLAY_ENABLE	EQU	1	; Global disable of all MED code.
STOP_AT_END	EQU	0	; Dont loop at end of sequence | TO VERIFY
START_POS		EQU	0	; After SEQ 0 jump to value in MED_START_POS
SKIP_TO_NEXT	EQU	0	; LMB to skip to next block. Just an example
STEP_SEQ		EQU	0	; Enable step sequencer in MED_STEPSEQ_POS
SONG_POS_TRACKING	EQU	1	; Keep track of song position in MED_SONG_POS
BLOCK_LINE_TRACKING	EQU	1	; Keep track of block line in MED_BLOCK_LINE
INSTR_TRACKING	EQU	1	; Tracks instruments#, notes and levels for each track
SPLIT_RELOCS	EQU	0	; Samples are expected at label MED_SAMPLES so all the rest can be in fast ram
SHOW_RASTER_USAGE	EQU	1	; Measure rasterlines used per frame by _IntHandler (MED_RASTER_*)
; #### KONEY ####

; #### OPTM ####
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
					; #### OPTM ####

;****** Timing control ******
VBLANK		EQU	0		;1 = use VBlank interrupt (when absolutely necessary)
CIAB		EQU	1		;1 = use CIA timers (default)
					; Please use CIAB whenever possible to avoid problems with variable
					; VBlank speeds and to allow the use of command F01 - FF0 (set tempo)
					; If both are set to 0, the timing is left for you (never set both to 1!!),
					; then you just call _IntHandler for each timing pulse.
					; ======
					; If you need vertical blanking timing, you can set VBLANK to 1 and CIAB to 0.
					; In normal use this is not recommended (because of the 16 % difference in
					; playing speed with NTSC and PAL Amigas), but if tight synchronization to
					; vertical blanking (e.g. in most demos/games) is required, VBLANK can be
					; used.
					; For VBlank timing, the song has to be composed with primary tempo of about
					; 33. The primary tempo cannot be changed with command F. Only the secondary
					; tempo control can be used (command 9).
					;============================================================================

					;If you are making a demo/game with only a single tune you'd like to
					;incorporate in the code (like "easyplayer.a" of MED V3), set the following
					;flag to 1. This requires an assembler with INCBIN (or equivalent) directive.
					;You have to insert the module name to the INCBIN statement (located near the
					;end of this file, on line 2052).
EASY		EQU	1
					;Call _startmusic to play the music, and _endmusic to stop it (before
					;exiting). Note: don't call _startmusic twice!! This would cause the module
					;to be relocated twice (= Guru). If you need to stop and continue playing,
					;don't use the EASY routines, use PlayModule/StopPlayer... instead.
					;============================================================================
					; The MMD structure offsets
mmd_id		EQU	0
mmd_modlen	EQU	4
mmd_songinfo	EQU	8
mmd_psecnum	EQU	12	; these two for MMD2s only!
mmd_pseq 		EQU	14	; these two for MMD2s only!
mmd_blockarr	EQU	16
mmd_smplarr	EQU	24
mmd_expdata	EQU	32
mmd_pstate	EQU	40	; <0 = play song, 0 = don't play, >0 = play block
mmd_pblock	EQU	42
mmd_pline 	EQU	44
mmd_pseqnum	EQU	46
mmd_counter	EQU	50
mmd_songsleft	EQU	51

; The Song structure
; Instrument data here (504 bytes = 63 * 8)
msng_numblocks	EQU	504
msng_songlen	EQU	506
msng_playseq	EQU	508
msng_deftempo	EQU	764
msng_playtransp	EQU	766
msng_flags	EQU	767
msng_flags2	EQU	768
msng_tempo2	EQU	769
; msng_trkvol applies to MMD0/MMD1 only.
msng_trkvol	EQU	770
msng_mastervol	EQU	786
msng_numsamples	EQU	787
; Fields below apply to MMD2 modules only.
msng_pseqs	EQU	508
msng_sections	EQU	512
msng_trkvoltbl	EQU	516
msng_numtracks	EQU	520
msng_numpseqs	EQU	522

; Instrument data
inst_repeat	EQU	0
inst_replen	EQU	2
inst_midich	EQU	4
inst_midipreset	EQU	5
inst_svol 	EQU	6
inst_strans	EQU	7

; Audio hardware offsets
ac_ptr		EQU	$00
ac_len		EQU	$04
ac_per		EQU	$06
ac_vol		EQU	$08

; Trackdata sizes
T03SZ		EQU	106
T415SZ		EQU	22
;offset of trk_audioaddr
TAAOFFS		EQU	24
;offset of trk_tempvol (was 102: the first tick after loading had volume 0 and a wrong period)
TTMPVOLOFFS	EQU	101

; Maximum number of tracks allowed. If you don't need this much tracks,
; you can decrease the number to save some space. (Be sure that the
; song really has no more than MAX_NUMTRACKS tracks. Minimum allowed
; value = 4.)
MAX_NUMTRACKS	EQU	4

; This value is used for MMD0/1 conversion. If MAX_NUMTRACKS <= 16,
; this should be the same. If MAX_NUMTRACKS > 16, this should be 16.
MAX_MMD1_TRACKS	EQU	4