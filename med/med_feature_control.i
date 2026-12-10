;****** Feature control ******
; The less features you include, the faster and shorter the play-routine  will be.

AUDDEV		EQU	0	;1 = allocate channels using audio.device
SYNTH		EQU	1	;1 = include synth-sound handler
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
STEP_SEQ		EQU	1	; Enable step sequencer in MED_STEPSEQ_POS
SONG_POS_TRACKING	EQU	1	; Keep track of song position in MED_SONG_POS
BLOCK_LINE_TRACKING	EQU	1	; Keep track of block line in MED_BLOCK_LINE
INSTR_TRACKING	EQU	1	; Tracks instruments#, notes and levels for each track
SPLIT_RELOCS	EQU	0	; Samples are expected at label MED_SAMPLES so all the rest can be in fast ram
DISPLAY_RASTER_USAGE	EQU	1	; Measure rasterlines used by each _IntHandler pass (MED_RASTER_*)
; #### KONEY ####

; #### OPTIM ####
; Speed optimizations for plain 68000, see OPTIMIZINGS.MD for details.
; OPTIM_GLOBAL is the master switch: every OPTIM_ flag below is multiplied
; by it, so 0 = all optimizations off (original code), 1 = each flag uses
; its own value. Set a single flag's value to 0 to exclude only that one.
OPTIM_GLOBAL	EQU	0	; 0 = all OPTIM_ off | 1 = use values below

; 1. DMA wait (_Wait1line/_StartDMA) - by far the biggest cost.
; The loop counts beam position changes, not time: on 68000 ~27 lines
; busy-waited (SYNTH=1) on every tick where a note triggers, under 1 line
; on fast CPUs (maybe the cause of the README Vampire pitch bug).
; 0 = original busy-wait
; 1 = wait a fixed time in rasterlines (VHPOSR), same on every CPU
; 2 = no wait: DMA on at end of tick N, loop ptr/len written at tick N+1
;     (a one-shot sample shorter than one frame may replay its start once)
; In both modes, DMA stop is moved early so processing overlaps the wait.
OPTIM_DMA_WAIT	EQU	OPTIM_GLOBAL*1
OPTIM_DMA_WAIT_LINES	EQU	4	; lines to wait in mode 1 (typ. 2-5, tune by ear)

; 2. Compute once per row what only changes once per row.
; DoFX calls GetBlockAddr/StoreBlockDims/GetCmdPointer (with MULU) on every
; tick: cache cmd pointers in AdvSngPtr (~250-350 cycles/tick). DoPreFXLoop
; reuses the note pointer from GetNoteDataAddr (page 0 cmd = note+2).
; MULU numtracks becomes LSL.W #4: needs every block to have exactly 4 tracks.
OPTIM_CACHE_ROW_PTRS	EQU	OPTIM_GLOBAL*1

; 3. Remove DIVU (~140 cycles) from per-tick effects.
; Arpeggio DIVU #3 -> modulo-3 table, retrigger 1F -> per-track countdown,
; triplets FF4/FF5 -> tempo2/3 computed when tempo2 changes (cmd 09).
OPTIM_NO_DIVU	EQU	OPTIM_GLOBAL*1

; 4. Skip empty effect slots before dispatching ChannelFX.
; An empty slot costs ~80 cycles (~320/tick for 4 tracks): test cmd+data
; word and trk_fxtype first, drop the redundant BGT.S in DoFX.
OPTIM_SKIP_EMPTY_FX	EQU	OPTIM_GLOBAL*1

; 5. Interrupt entry/exit.
; Do the early-exit checks (bpm counter, no module, stopped) before MOVEM.
; With exec (VBLANK/CIAB=1) D0/D1/A0/A1/A5/A6 are scratch: save only
; D2-D7/A2-A4 (~32 cycles). Full save kept when _IntHandler is called
; directly (VBLANK=0 and CIAB=0), which also avoids exec dispatch overhead.
OPTIM_INT_ENTRY	EQU	OPTIM_GLOBAL*1

; 6. Smaller savings, worth having when combined.
; 6a. Unroll the 4-track loops with a fixed T03SZ step instead of (A1)+
;     and CMP.W numtracks-DB(A6),D7 (~20-30 cycles/iteration); inline the
;     four BSR .pushnewvals in _StartDMA.
OPTIM_UNROLL_TRACKS	EQU	OPTIM_GLOBAL*1
; 6b. Access MED_SONG_POS, MED_BLOCK_LINE, MED_STEPSEQ_POS, MED_TRK_0_INST,
;     MED_TRK_0_COUNT as xxx-DB(A6) instead of absolute long (~4 cycles each).
OPTIM_DB_RELATIVE	EQU	OPTIM_GLOBAL*1
; 6c. Instrument tracking: MOVE.L instead of single-register MOVEM, and
;     MOVE.B D3,(A2) / MOVE.B D0,1(A2) instead of (A2)+ ... SUBQ #1,A2.
OPTIM_INSTR_TRACKING	EQU	OPTIM_GLOBAL*1
; 6d. Note loop: don't push/pop A1 for every note played, use a register
;     _PlayNote doesn't touch or reload the pointer from D7.
OPTIM_NOTE_LOOP_REGS	EQU	OPTIM_GLOBAL*1
; 6e. UpdatePerVol: drop the MOVEQ #0,D0, only a byte is written.
OPTIM_UPDATEPERVOL	EQU	OPTIM_GLOBAL*1
; 6f. Replace MULU/MULS in synth volume and vibrato/tremolo with lookups:
;     65x65 byte volume table (~4 KB) and pre-scaled sine tables.
OPTIM_MUL_TABLES	EQU	OPTIM_GLOBAL*1
; 6g. Fixed module format: the CMP.B #'2',3(A2) checks become compile-time.
;     0 = detect at runtime (original) | 1 = MMD0/MMD1 only | 2 = MMD2 only
OPTIM_FIXED_FORMAT	EQU	OPTIM_GLOBAL*0
; #### OPTIM ####

;****** Timing control ******
VBLANK		EQU	1	;1 = use VBlank interrupt (when absolutely necessary)
CIAB		EQU	0	;1 = use CIA timers (default)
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
TTMPVOLOFFS	EQU	102

; Maximum number of tracks allowed. If you don't need this much tracks,
; you can decrease the number to save some space. (Be sure that the
; song really has no more than MAX_NUMTRACKS tracks. Minimum allowed
; value = 4.)
MAX_NUMTRACKS	EQU	4

; This value is used for MMD0/1 conversion. If MAX_NUMTRACKS <= 16,
; this should be the same. If MAX_NUMTRACKS > 16, this should be 16.
MAX_MMD1_TRACKS	EQU	4