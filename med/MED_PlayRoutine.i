;============================================================================
;	proplayer.a
;	~~~~~~~~~~~
; $VER: proplayer 6.3 (19.06.1995)
;
; The music player routine for MMD0/MMD1/MMD2 MED/OctaMED
; four-channel modules.
;
; Copyright � 1995 Teijo Kinnunen AND RBF Software.
;
; Written by Teijo Kinnunen.
; Comments/questions/bug repoRTS can be sent to:
;	Teijo Kinnunen
;	Oksantie 19
;	FIN-86300  OULAINEN
;	FINLAND
;	email: Teijo.Kinnunen@oulu.fi
;
; See OctaMED docs for conditions about using these routines.
; Comments/questions about distribution AND usage conditions
; should be directed to RBF Software. (Email: rbfsoft@cix.compulink.co.uk)
;============================================================================
; REFACTOR, DEBUG, EXTENDED FEATURES BY KONEY | koney.org | github.com/KONEY
; KONEY Version 1.0 | 30.10.2021
; KONEY Version 1.2 | 30.04.2022 | NO MORE AURA/MIDI CODE | BIG REFACTOR
;============================================================================
; -------- OPTM: OPTM_DMA_IRQ = mode 1 (fixed lines) + INTREQ latch wait | OPTM
OPTM_DMA_IRQ	SET	0
OPTM_DMA_QOFF	SET	0
	IFEQ OPTM_DMA_WAIT-1
OPTM_DMA_IRQ	SET	OPTM_DMA_IRQWAIT
OPTM_DMA_QOFF	SET	OPTM_DMA_QUICKOFF
	ENDC
	IFNE OPTM_DMA_WAIT
	IFLT OPTM_DMA_WAIT_LINES-1
	FAIL	"OPTM_DMA_WAIT_LINES must be 1 or more"
	ENDC
	IFGT OPTM_DMA_WAIT_LINES-100
	FAIL	"OPTM_DMA_WAIT_LINES must be 100 or less"
	ENDC
	ENDC
	IFNE OPTM_DMA_IRQ*OPTM_DMA_FASTTMO
OPTM_DMA_SLOTEND	EQU	$28		;hpos past the audio DMA slots ($0D-$13) + margin | OPTM
	ENDC
	;SECTION	"Code",CODE
	IFNE OPTM_FAST_DOFX*OPTM_UNROLL_TRACKS*OPTM_CACHE_ROW_PTRS
FASTDOFX	EQU	1		;4-track DoFX fast path (see DoFX) | OPTM
	ELSE
FASTDOFX	EQU	0
	ENDC
	IFNE OPTM_RASTER_INLINE*SHOW_RASTER_USAGE*OPTM_INT_ENTRY*(CIAB|VBLANK)
RASTER_A6	EQU	1		;monitor end uses A6 = DB (not restored by exec MOVEM) | OPTM
	ELSE
RASTER_A6	EQU	0		;monitor end uses A1 = DB | OPTM
	ENDC
; OPTM_NOTE_BATCH: row notes of 4 tracks batched (needs 6a and 10) | OPTM
OPT_NB_ON	EQU	OPTM_NOTE_BATCH*OPTM_UNROLL_TRACKS*OPTM_NOTE_TABLE	; | OPTM
OPT_NB_WRAP	EQU	OPT_NB_ON*OPTM_NOTE_WRAP	;note range from notewrap | OPTM
	IFNE OPTM_FX_SKIPDEAD*FASTDOFX*(1-PLAYMMD0)*OPTM_SKIP_EMPTY_FX
OPT_FXDEAD	EQU	1		;DoFX fast path skips commands that do nothing (see DoFX) | OPTM
	ELSE
OPT_FXDEAD	EQU	0
	ENDC
	IFNE OPTM_UPV_FAST*FASTDOFX*(1-RELVOL)
OPT_UPVF	EQU	1		;DoFX fast path: UpdatePerVol memory to memory (see OPT_UPDV) | OPTM
	ELSE
OPT_UPVF	EQU	0
	ENDC
	IFNE OPTM_INT_EXIT*OPTM_INT_ENTRY*(RASTER_A6|(1-SHOW_RASTER_USAGE))
OPT_QXNEAR	EQU	1		;quick exits of _IntHandler just before it (short branches) | OPTM
	ELSE
OPT_QXNEAR	EQU	0
	ENDC
; -------- OPTM_NB_HYBRID, OPTM_NB_SPTR, OPTM_OFFPER_A1: on when what they
; build on is on (17a, 17e, 17f) | OPTM
	IFNE OPTM_OFFPER_A1*OPTM_DMA_WAIT*OPTM_DMA_FASTEND
OPT_OFA1	EQU	1		;OPT_OFFPER: A1 not saved, _PlayNote reloads it | OPTM
	ELSE
OPT_OFA1	EQU	0		; | OPTM
	ENDC
OPT_NBHY	EQU	OPTM_NB_HYBRID*OPTM_NOTE_BATCH*OPTM_UNROLL_TRACKS*OPTM_NOTE_TABLE*SYNTH	;hybrids inline in the batch | OPTM
	IFNE OPTM_NB_SPTR*OPTM_NOTE_BATCH*OPTM_UNROLL_TRACKS*OPTM_NOTE_TABLE*SYNTH*OPTM_DMA_WAIT
OPT_NBSP	EQU	1		;OPT_NB2: trk_synthptr cleared by its old period test | OPTM
	ELSE
OPT_NBSP	EQU	0		; | OPTM
	ENDC
	IFNE OPTM_DMA_OLDPER*FASTDOFX*OPTM_DMA_IRQ
OPT_OLDPER	EQU	1		;DoFX stamps its period writes, _StartDMA may wait for the old period only | OPTM
	ELSE
OPT_OLDPER	EQU	0
	ENDC
; OPTM_SYNTH_NOA3 (18c): the synth handler does not save/load A3 | OPTM
OPT_SYNA3	EQU	OPTM_SYNTH_NOA3*SYNTH			; | OPTM
; OPTM_HOLD_INLINE (18d): DoFX fast path counts holds down inline | OPTM
OPT_HOLDI	EQU	OPTM_HOLD_INLINE*FASTDOFX*HOLD			; | OPTM
; OPTM_SYNTH_TVOL (18e): OPT_UPDF takes a synth track's tempvol from D4 | OPTM
OPT_STVOL	EQU	OPTM_SYNTH_TVOL*SYNTH*FASTDOFX*(1-OPT_UPVF)			; | OPTM
; OPTM_SYNTH_VOL64 (18g): synth volume 64: no MULU for trk_tempvol | OPTM
OPT_SYN64	EQU	OPTM_SYNTH_VOL64*SYNTH			; | OPTM
; OPTM_HOLD_IDLE (18f): effect ticks test hold/fade only on the tracks
; that held or faded at the row tick (hfmask) | OPTM
OPT_HMASK	EQU	OPTM_HOLD_IDLE*OPT_HOLDI*OPT_FXLIVE			; | OPTM
OPTHMREC	SET	0			;1: OPT_HOLDF records hfmask bits in D4 | OPTM
; -------- MAX_NUMTRACKS > 4: tracks 4.. have a 22 byte struct (T415SZ) and
; no Paula channel. Their notes, holds and portamentos must be stopped by
; the track guards of CHECK (_PlayNote, HoldAndFade, DoPreFX 03 and FFD),
; else (CHECK = 0) they write past the structs (trackdataptrs, low memory
; through trk_audioaddr) and set DMACON bits 4-7. MAX_NUMTRACKS = 4: the
; guards stay as CHECK says (no change).
	IFGT MAX_NUMTRACKS-4
TRKCHK	EQU	1			;track guards always on | FIX
	ELSE
TRKCHK	EQU	CHECK			;as before | FIX
	ENDC
	IFNE EASY
		XDEF	_startmusic,_endmusic
		
_startmusic:
	LEA	MED_MODULE,A2
	BSR.S	_RelocModule
	BSR.W	_InitPlayer
	LEA	MED_MODULE,A0
	BRA.W	_PlayModule

_endmusic:
	BRA.W	_RemPlayer
; ***** The relocation routine *****
; NOTE: The module pointer is passed in register A0 (FALSE). Use stubs with C.
reloci:			; ** RELOC SAMPLES **
	MOVE.L	mmd_smplarr(A2),D0
	BEQ.S	.xloci
	MOVEA.L	D0,A0
	MOVEQ	#0,D0
	MOVE.B	msng_numsamples(A1),D0	; number of samples
	SUBQ.B	#1,D0
	IFNE SPLIT_RELOCS
	MOVE.L	#MED_SAMPLES,D7		; NEW POINTER
	SUB.L	(A0),D7			; NEW OFFSET
	ENDC
	.relocs:
	IFNE SPLIT_RELOCS
	BSR.S	relocSample		; FOR SAMPLES ONLY
	ENDC
	IFEQ SPLIT_RELOCS
	BSR.S	relocentr			; original SUBroutine
	ENDC
	MOVE.L	-4(A0),D3			; sample ptr
	BEQ.S	.nosyn
	MOVE.L	D3,A3
	TST.W	4(A3)
	BPL.S	.nosyn			; type >= 0
	MOVE.W	20(A3),D2			; number of waveforms
	LEA	278(A3),A3		; ptr to wf ptrs
	SUBQ.W	#1,D2
	.relsyn:
	ADD.L	D3,(A3)+
	DBF	D2,.relsyn
	.nosyn:
	DBF	D0,.relocs
	.xloci:
	RTS

	IFNE SPLIT_RELOCS
relocSample:
	TST.L	(A0)
	BEQ.S	.norel
	ADD.L	D7,(A0)+
	RTS
	.norel:
	ADDQ.L	#4,A0
	RTS
	ENDC
relocentr:
	TST.L	(A0)
	BEQ.S	.norel
	ADD.L	D1,(A0)+
	RTS
	.norel:
	ADDQ.L	#4,A0
	RTS

_RelocModule:
	MOVEM.L	A2-A4/D2-D4,-(SP)
	MOVE.L	A2,D1			; D1 = ptr to start of module
	BSR.S	.relocp
	MOVEA.L	mmd_songinfo(A2),A1
	BSR.S	reloci
	MOVE.B	mmd_songsleft(A2),D4
	.rel_lp:
	BSR.S	.relocb
	CMP.B	#'2',3(A2)		; MMD2?
	BNE.S	.norelmmD2
	BSR.W	.relocmmD2sng
	.norelmmD2:
	MOVE.L	mmd_expdata(A2),D0
	BEQ.S	.rel_ex
	MOVE.L	D0,A0
	BSR.S	relocentr
	BSR.S	relocentr
	ADDQ.L	#4,A0
	; We reloc the pointers of MMD0exp, so anybody who needs them can easily read theM.
	BSR.S	relocentr			; annotxt
	ADDQ.L	#4,A0			; annolen
	BSR.S	relocentr			; InstrInfo
	ADDQ.L	#8,A0
	BSR.S	relocentr			; rgbtable (not useful for most people)
	ADDQ.L	#4,A0			; skip channelSPlit
	BSR.S	relocentr			; NotationInfo
	BSR.S	relocentr			; songname
	ADDQ.L	#4,A0			; skip song name length
	BSR.S	relocentr			; MIDI dumps
	BSR.S	.relocmdd
	SUBQ.B	#1,D4			; songs left..?
	BCS.S	.rel_ex
	MOVE.L	D0,A0
	MOVE.L	(A0),D0
	BEQ.S	.rel_ex
	MOVE.L	D0,A2
	BSR.S	.relocp
	MOVEA.L	8(A2),A1
	BRA.S	.rel_lp
	.rel_ex:
	MOVEM.L	(SP)+,D2-D4/A2-A4
	RTS
	.relocp:
	LEA	mmd_songinfo(A2),A0
	BSR.S	relocentr
	ADDQ.L	#4,A0
	BSR.S	relocentr
	ADDQ.L	#4,A0
	BSR.S	relocentr
	ADDQ.L	#4,A0
	BRA.S	relocentr
	.relocb:
	MOVE.L	mmd_blockarr(A2),D0
	BEQ.S	.xlocb
	MOVEA.L	D0,A0
	MOVE.W	msng_numblocks(A1),D0
	SUBQ.B	#1,D0
	.rebl:
	BSR	relocentr
	DBF	D0,.rebl
	CMP.B	#'T',3(A2)		; MMD0 (= MCNT)
	BEQ.S	.xlocb
	CMP.B	#'1',3(A2)		; test MMD type
	BGE.S	.relocbi
	.xlocb:
	RTS
	.relocmdd:
	MOVE.L	D0,-(SP)
	TST.L	-(A0)
	BEQ.S	.xlocmdd
	MOVEA.L	(A0),A0
	MOVE.W	(A0),D0			; # of msg dumps
	ADDQ.L	#8,A0
	.mddloop:
	BEQ.S	.xlocmdd
	BSR	relocentr
	BSR.S	.relocdmp
	SUBQ.W	#1,D0
	BRA.S	.mddloop
	.xlocmdd:
	MOVE.L	(SP)+,D0
	RTS
	.relocdmp:
	MOVE.L	-4(A0),D3
	BEQ.S	.xlocdmp			; save
	exg.L	A0,D3
	ADDQ.L	#4,A0
	BSR	relocentr	 		; reloc data pointer
	MOVE.L	D3,A0			; restore
	.xlocdmp:
	RTS
	.relocbi:
	MOVE.W	msng_numblocks(A1),D0
	MOVE.L	A0,A3
	.Biloop:
	SUBQ.W	#1,D0
	BMI.S	.xlocdmp
	MOVE.L	-(A3),A0
	ADDQ.L	#4,A0
	BSR	relocentr			; BlockInfo ptr
	TST.L	-(A0)
	BEQ.S	.Biloop
	MOVE.L	(A0),A0
	BSR	relocentr			; hldata
	BSR	relocentr			; block name
	ADDQ.L	#4,A0			; skip blocknamelen
	BSR	relocentr			; pagetable
	TST.L	-(A0)
	BNE.S	.relocpgtbl
	BRA.S	.Biloop
	.relocmmD2sng:			; take care of the new features of MMD2s
	MOVE.L	mmd_songinfo(A2),A0
	LEA	msng_pseqs(A0),A0
	BSR	relocentr			; playseqtable
	BSR	relocentr			; sectiontable
	BSR	relocentr			; trackvols
	MOVE.W	2(A0),D0			; numpseqs
	MOVE.L	-12(A0),A0		; get back to playseqtable
	SUBQ.W	#1,D0
	.psqtblloop:
	BSR	relocentr
	DBF	D0,.psqtblloop
	RTS
	.relocpgtbl:
	MOVEA.L	(A0),A4			; page table list hdr
	MOVE.W	(A4),D2
	SUBQ.W	#1,D2
	LEA	4(A4),A0
	.pgtblloop:
	BSR	relocentr
	DBF	D2,.pgtblloop
	BRA	.Biloop
	RTS
	ENDC

; -------- _ChannelOff: Turn off a channel -------------------------------
_ChannelOff:	;D0 = channel #
		LEA	DB,A0
		LEA	trackdataptrs-DB(A0),A1
		LSL.W	#2,D0
		ADDA.W	D0,A1
		LSR.W	#2,D0
		MOVEA.L	(A1),A1
		MOVE.B	trk_outputdev(A1),D1
		BNE.S	.notamigatrk
		.notcomidi:
		CMP.B	#4,D0
		BGE.S	.notamigatrk
	; -------- TURN OFF AMIGA-CHANNEL ----------------------------------------
	IFNE SYNTH
		CLR.L	trk_synthptr(A1)
		CLR.B	trk_synthtype(A1)
	ENDC
		CLR.W	trk_soffset(A1)
		MOVEQ	#1,D1
		LSL.W	D0,D1
		MOVE.W	D1,$dff096
		.notamigatrk:
		RTS

; -------- SoundOff: Turn off all channels -------------------------------
SoundOff:
		MOVE.L	D2,-(SP)
		MOVEQ	#MAX_NUMTRACKS-1,D2
		.SO_loop0:
		MOVE.L	D2,D0
		BSR.S	_ChannelOff
		DBF	D2,.SO_loop0
		CLR.L	_module			;play nothing
		MOVE.L	(SP)+,D2
		.SO_RTS:
		RTS

	IFNE OPTM_NOTE_TABLE
; -------- OPTM_NOTE_TABLE: rest of a table note (same code as _PlayNote) --
; Range check of the note, period, then the precalculated sample values.
; D1 = note - 1, A0 = table entry + 4, A5 = track | OPTM
OPT_NOTEPER:	MACRO
		.pnt_tlw\@:
		TST.B	D1
		BPL.S	.pnt_nlow\@
		ADD.B	#12,D1			;note was too low, octave up
		BRA.S	.pnt_tlw\@
		.pnt_nlow\@:
		CMP.B	#62,D1
		BLE.S	.pnt_nhi\@
		SUB.B	#12,D1			;note was too high, octave down
		.pnt_nhi\@:
		MOVE.B	trk_finetune(A5),D2		;finetune value
		ADD.B	D2,D2
		ADD.B	D2,D2			;multiply by 4...
		EXT.W	D2			;extend
		LEA	_periodtable+32-DB(A6),A1
		MOVEA.L	0(A1,D2.W),A1		;period table ADDress
		MOVE.L	A1,trk_periodtbl(A5)
		ADD.B	D1,D1
		MOVE.W	0(A1,D1.W),D5		;period (D5.W is used by DoFX) | OPTM
		MOVE.W	D5,trk_prevper(A5)
		MOVEA.L	trk_audioaddr(A5),A1	;base of this channel's regs
		MOVE.L	(A0)+,(A1)+		;ac_ptr | OPTM
		MOVE.W	(A0)+,(A1)		;ac_len | OPTM
		MOVE.L	(A0)+,trk_sampleptr(A5)	;loop ptr (or _chipzero) | OPTM
		MOVE.W	(A0),trk_samplelen(A5)	;loop len (or 1) | OPTM
		ENDM
	IFNE SYNTH
; -------- OPTM_NOTE_TABLE: = handleSynthnote\.hSn2 with D0 = 0 ----------
; \1 = data register holding trk_synthptr | OPTM
OPT_HSN2:	MACRO
		LEA	trk_arpgoffs(A5),A1
		MOVE.L	D0,(A1)+			;arpgoffs, arpsoffs | OPTM
		MOVE.L	D0,(A1)+			;volxcnt, wfxcnt, volcmd | OPTM
		BTST	#0,trk_miscflags(A5)
		BEQ.S	.hsn_nocmdE\@
		ADDQ.L	#2,A1			;cmd E given, don't cLEAr trk_wfcmd!
		MOVE.W	D0,(A1)+			;volwait, wfwait | OPTM
		BRA.S	.hsn_wf\@
		.hsn_nocmdE\@:
		MOVE.L	D0,(A1)+			;wfcmd, volwait, wfwait | OPTM
		.hsn_wf\@:
		MOVE.L	D0,(A1)+			;synthvibspd, wfchgspd | OPTM
		MOVE.L	D0,(A1)+			;perchg, envptr | OPTM
		MOVE.L	D0,(A1)+			;envptr, synvibdep | OPTM
		MOVE.L	#sinetable,(A1)+		;synvibwf
		MOVE.W	D0,(A1)+			;synviboffs | OPTM
		MOVEA.L	\1,A0			;synth instrument | OPTM
		MOVE.W	18(A0),(A1)+		;initvolxspd, initwfxspd
		MOVE.B	D0,(A1)			;volchgspd | OPTM
		ENDM
	ENDC
	ENDC

	IFNE OPTM_DMA_WAIT
; -------- OPTM: DMAoffper = longest period playing on the channels stopped
; in this tick, for _StartDMA. Must run before trk_prevper/trk_synthptr are
; changed by the new note. A5 = track, A6 = DB, trashes D2 | OPTM
; OPTM_DMA_FASTEND: a period above 448 goes to DMAoffbig, DMAoffper = 449
; (the quick test fails), and the channel's AUDxPER is set to 124 (it is
; already stopped): Paula ends the sample it is on, then the 2nd byte of the
; word lasts 124 (or the new period, if written before), not the old period.
; DMAfepos = beam after that write. See _DMAWaitOff. DMAoffper stays <= 449
; (also in OPTM_NOTE_BATCH): a period above it always gets past the 1st
; test, a shorter one after a fast-ended stop needs no record. | OPTM
OPT_OFFPER:	MACRO
		MOVE.W	trk_prevper(A5),D2		;old period | OPTM
	IFNE SYNTH
		TST.L	trk_synthptr(A5)
		BEQ.S	.ofp_cmp\@
		CMP.W	trk_newper(A5),D2		;synth: the period last pushed | OPTM
		BCC.S	.ofp_cmp\@
		MOVE.W	trk_newper(A5),D2
		.ofp_cmp\@:
	ENDC
		CMP.W	DMAoffper-DB(A6),D2
		BLS.S	.ofp_x\@
	IFNE OPTM_DMA_FASTEND
		CMP.W	#448,D2
		BHI.S	.ofp_big\@		;low note: end its word fast | OPTM
	ENDC
		MOVE.W	D2,DMAoffper-DB(A6)		;longest so far | OPTM
	IFNE OPTM_DMA_FASTEND
		BRA.S	.ofp_x\@			; | OPTM
		.ofp_big\@:
		MOVE.W	#449,DMAoffper-DB(A6)	;exact wait in _DMAWaitOff | OPTM
	IFEQ OPT_OFA1
		MOVE.L	A1,-(SP)			; | OPTM
	ENDC
		MOVEA.L	trk_audioaddr(A5),A1	;(17f: A1 is reloaded after it) | OPTM
		MOVE.W	#124,ac_per(A1)		;2nd byte of its last word at 124 | OPTM
	IFEQ OPT_OFA1
		MOVEA.L	(SP)+,A1			; | OPTM
	ENDC
		MOVE.L	$dff004,DMAfepos-DB(A6)	;beam after the write | OPTM
		CMP.W	DMAoffbig-DB(A6),D2
		BLS.S	.ofp_x\@
		MOVE.W	D2,DMAoffbig-DB(A6)		;longest fast-ended period | OPTM
	ENDC
		.ofp_x\@:
		ENDM
	ENDC

; -------- _PlayNote: The note playing routine ---------------------------
_PlayNote:	;D7(w) = trk #, D1 = note #, D3(w) = instr # A3 = ADDr of instr
	IFNE OPTM_NOTE_TABLE
	; -------- OPTM: precalculated instrument? (see BuildNoteTable)
	; A3 = 0 (no instrument yet) never matches a guard: tested below. | OPTM
		MOVE.W	D3,D0			;instr # (0-62) | OPTM
		LSL.W	#4,D0			;16 bytes per entry | OPTM
		LEA	notetab-DB(A6,D0.W),A0	;notetab is at DB | OPTM
		MOVE.W	trk_outputdev(A5),D2	;+ trk_fxtype (0 here) | OPTM
		OR.W	trk_soffset(A5),D2		;sample offset? | OPTM
		BNE.S	.pnt_slow			;MIDI/offset: normal code | OPTM
	IFGT MAX_NUMTRACKS-4
		CMP.B	#4,D7
		BGE.S	.pnt_slow			;not an Amiga channel | OPTM
	ENDC
		MOVE.L	(A0)+,D0			;guard = A3 (+1 if hybrid) | OPTM
		SUB.L	A3,D0
		BEQ.W	.pnt_smp			;sample | OPTM
	IFNE SYNTH
		SUBQ.L	#1,D0
		BEQ.W	.pnt_hyb			;hybrid | OPTM
		BVS.W	.pnt_syn			;synth (guard = A3 ^ $80000000) | OPTM
	ENDC
		.pnt_slow:			;not in the table | OPTM
	ENDC
	; -------- CHECK INSTRUMENT (existence, type) ----------------------------
		MOVE.L	A3,D4
		BEQ.S	SoundOff\.SO_RTS
		MOVEQ	#0,D4
		BSET	D7,D4			;D4 is mask for this channel
		MOVEA.L	mmd_smplarr(A2),A0
		ADD.W	D3,D3			;D3 = instr.num << 2
		ADD.W	D3,D3
		MOVE.L	0(A0,D3.W),D5		;get ADDress of instrument
	IFNE CHECK
		BEQ.W	.pnote_RTS			; NO!!!
	ENDC
	; -------- ADD TRANSPOSE -------------------------------------------------
		.inmem:
		ADD.B	msng_playtransp(A4),D1	;ADD play tranSPose
		ADD.B	inst_strans(A3),D1		;AND instr. tranSPose
		MOVE.B	trk_outputdev(A5),D3
		;BEQ.S	.pn_offami
		;BRA.S	noprevmidi		;dunno.. unsupported type
	; -------- TURN OFF CHANNEL DMA, IF REQUIRED -----------------------------
		.pn_offami:
		CMP.B	#4,D7
		BGE.S	.noDMAoff			;track #�>= 4: not an Amiga channel
		MOVE.L	D5,A1
	IFNE SYNTH
		TST.L	D5
		BEQ.S	.StpDMA
		TST.B	trk_synthtype(A5)
		BLE.S	.StpDMA			;prev. type = sample/hybrid
		CMP.W	#-1,4(A1)			;type == SYNTHETIC??
		BEQ.S	.noStpDMA
	ENDC
		.StpDMA:
	IFNE OPT_NB_ON
		BTST	D7,DMAprestop-DB(A6)	;stopped by OPTM_NOTE_BATCH? | OPTM
		BNE.S	.noStpDMA			;yes: don't stop it again | OPTM
	ENDC
		MOVE.W	D4,$dff096		;stop this channel (DMAcon)
	IFNE OPTM_DMA_WAIT
		MOVE.L	$dff004,DMAoffpos-DB(A6)	;time-stamp the stop | OPTM
		OPT_OFFPER			;its period sets the wait | OPTM
	IFEQ OPTM_DMA_IRQ
		ST	DMAoffpend-DB(A6)		;_StartDMA must wait | OPTM
	ELSE
		OR.W	D4,DMAoffmsk-DB(A6)		;stopped channels: wait, latch | OPTM
	ENDC
	ENDC
		.noStpDMA:
	IFNE SYNTH
		CLR.L	trk_synthptr(A5)
	ENDC
		.noDMAoff:
		SUBQ.B	#1,D1
	; -------- TEST OUTPUT DEVICE AND BRANCH IF NOT STD ----------------------
		TST.B	trk_outputdev(A5)
		BNE.W	handlenonstdout
	; -------- SET SOME AMIGA-CHANNEL PARAMETERS -----------------------------
	IFNE TRKCHK
		CMP.W	#4,D7			;track > 3???
		BGE.W	.pnote_RTS			;no Amiga instruments here!!!
	ENDC
	; hANDle decay (for tracks 0 - 3 only!!)
	IFNE HOLD
		CLR.B	trk_fadespd(A5)		;no fade yet..
		MOVE.B	trk_initdecay(A5),trk_decay(A5) ;set decay
	ENDC
		CLR.W	trk_vibroffs(A5)		;CLR viBRAto/tremolo offset
		OR.W	D4,DMAonmsk-DB(A6)
		MOVE.L	D5,A0
	IFNE SYNTH
	; -------- IF SYNTH NOTE, CALL SYNTH ROUTINE -----------------------------
		TST.W	4(A0)
		BMI.W	handleSynthnote
		CLR.B	trk_synthtype(A5)
	ENDC
	; -------- CHECK NOTE RANGE ----------------------------------------------
		.tlwtst0:
		TST.B	D1
		BPL.S	.notenot2low
		ADD.B	#12,D1			;note was too low, octave up
		BRA.S	.tlwtst0
		.notenot2low:
		CMP.B	#62,D1
		BLE.S	.endpttest
		SUB.B	#12,D1			;note was too high, octave down
		.endpttest:
		MOVEQ	#0,D2
		MOVEQ	#0,D3
		MOVEQ	#6,D4			;skip (stereo+hdr) offset
		LEA	_periodtable+32-DB(A6),A1
		MOVE.B	trk_finetune(A5),D2		;finetune value
		ADD.B	D2,D2
		ADD.B	D2,D2			;multiply by 4...
		EXT.W	D2			;extend
		MOVEA.L	0(A1,D2.W),A1		;period table ADDress
		MOVE.W	4(A0),D0			;(Instr hdr in A0)
		BTST	#5,D0
		BEQ.S	.gid_nostereo
		MOVE.B	D7,D5
		AND.B	#3,D5
		BEQ.S	.gid_nostereo		;ch 0/4 = play left (norM.)
		CMP.B	#3,D5
		BEQ.S	.gid_nostereo		;also for ch 3/7
		ADD.L	(A0),D4			;play right channel
		.gid_nostereo:
	IFNE IFFMOCT
		AND.W	#$F,D0
		BNE.S	.gid_notnormal		;note # in D1 (0 - ...)
	ENDC
		.gid_cont_ext:
		MOVE.L	A1,trk_periodtbl(A5)
		ADD.B	D1,D1
		MOVE.W	0(A1,D1.W),D5		;put period to D5
		MOVE.L	A0,D0
		MOVE.L	(A0),D1			;length
		ADD.L	D4,D0			;skip hdr AND stereo
		ADD.L	D0,D1			;sample end pointer
		MOVE.W	inst_repeat(A3),D2
		MOVE.W	inst_replen(A3),D3
	IFNE IFFMOCT
		BRA	.gid_setrept
		.gid_addtable:
		DC.B	0,6,12,18,24,30
		.gid_divtable:
		DC.B	31,7,3,15,63,127
		.gid_notnormal:
		CMP.W	#7,D0
		BLT.S	.gid_not_ext
		SUBA.W	#48,A1
		BRA.S	.gid_cont_ext
		.gid_not_ext:
		MOVE.L	D7,-(SP)
		MOVEQ	#0,D7
		MOVE.W	D1,D7
		DIVU	#12,D7			;octave #
		MOVE.L	D7,D5
		CMP.W	#6,D7			;if oct > 5, oct = 5
		BLT.S	.nohioct
		MOVEQ	#5,D7
		.nohioct:
		SWAP	D5			;note number in this oct (0-11) is in D5
		MOVE.L	(A0),D1
		CMP.W	#6,D0
		BLE.S	.nounrecit
		MOVEQ	#6,D0
		.nounrecit:
		ADD.B	.gid_addtable-1(PC,D0.W),D7
		MOVE.B	.gid_divtable-1(PC,D0.W),D0
		DIVU	D0,D1			;get length of the highest octave
		SWAP	D1
		CLR.W	D1
		SWAP	D1
		MOVE.L	D1,D0			;D0 AND D1 = length of the 1st oct
		MOVE.W	inst_repeat(A3),D2
		MOVE.W	inst_replen(A3),D3
		MOVEQ	#0,D6
		MOVE.B	.Shiftcnt(PC,D7.W),D6
		LSL.W	D6,D2
		LSL.W	D6,D3
		LSL.W	D6,D1
		MOVE.B	.mullencnt(PC,D7.W),D6
		MULU	D6,D0			;offset of this oct from 1st oct
		ADD.L	A0,D0			;ADD base ADDress to offset
		ADD.L	D4,D0			;skip header + stereo
		ADD.L	D0,D1
		MOVE.L	A1,trk_periodtbl(A5)
		ADD.B	.octstart(PC,D7.W),D5
		ADD.B	D5,D5
		MOVE.W	0(A1,D5.W),D5
		MOVE.L	(SP)+,D7
		BRA.S	.gid_setrept
		.Shiftcnt:
		DC.B	4,3,2,1,1,0,2,2,1,1,0,0,1,1,0,0,0,0
		DC.B	3,3,2,2,1,0,5,4,3,2,1,0,6,5,4,3,2,1
		.mullencnt:	
		DC.B	15,7,3,1,1,0,3,3,1,1,0,0,1,1,0,0,0,0
		DC.B	7,7,3,3,1,0,31,15,7,3,1,0,63,31,15,7,3,1
		.octstart:		
		DC.B	12,12,12,12,24,24,0,12,12,24,24,36,0,12,12,24,36,36
		DC.B	0,12,12,24,24,24,12,12,12,12,12,12,12,12,12,12,12,12
	ENDC
		.gid_setrept:
		ADD.L	D2,D2
		ADD.L	D0,D2			;rep. start pointer
		CMP.W	#1,D3
		BHI.S	.gid_noreplen2
		MOVEQ	#0,D3			;no repeat
		BRA.S	.gid_cont
		.gid_noreplen2:
		ADD.L	D3,D3
		ADD.L	D2,D3			;rep. end pointer
	; -------- CALCULATE START/END ADDRESSES ---------------------------------
		.gid_cont:
		MOVEQ	#0,D4
		MOVE.W	trk_soffset(A5),D4
		ADD.L	D4,D0
		CMP.L	D0,D1
		BHI.S	.pn_nooffsovf
		SUB.L	D4,D0
		.pn_nooffsovf:
		MOVEA.L	trk_audioaddr(A5),A1	;base of this channel's regs
		MOVE.L	D0,(A1)+			;push ac_ptr
		MOVEQ	#0,D4
		MOVE.B	trk_previnstr(A5),D4
		LEA	flags-DB(A6),A0
		BTST	#0,0(A0,D4.W)		;test flags.SSFLG_LOOP
		BNE.S	.repeat
		MOVE.L	#_chipzero,trk_sampleptr(A5)	;pointer of zero word
		MOVE.W	#1,trk_samplelen(A5)	;length: 1 word
		SUB.L	D0,D1
		LSR.L	#1,D1			;shift length right
		MOVE.W	D1,(A1)+			;AND push to ac_len
		BRA.S	.retsn1
		.repeat:
		MOVE.L	D2,trk_sampleptr(A5)
		MOVE.L	D3,D1
		SUB.L	D0,D1
		LSR.L	#1,D1
		MOVE.W	D1,(A1)+			;ac_len
		SUB.L	D2,D3
		LSR.L	#1,D3
		MOVE.W	D3,trk_samplelen(A5)
		.retsn1:
		MOVE.W	D5,trk_prevper(A5)
	IFNE SYNTH
		TST.B	trk_synthtype(A5)
		BNE.W	handleSynthnote\.hSn2
	ENDC
		.pnote_RTS: RTS

	IFNE OPTM_NOTE_TABLE
	; -------- OPTM: sample instrument from the table, D0 = 0 ----------------
	; Same results as the code above for: Amiga channel, output device 0,
	; no sample offset, sample (not stereo/multi-octave). D5.W = period.
		.pnt_smp:
		ADD.B	msng_playtransp(A4),D1	;ADD play tranSPose
		ADD.B	inst_strans(A3),D1		;AND instr. tranSPose
		MOVEQ	#0,D4
		BSET	D7,D4			;D4 is mask for this channel
		MOVE.W	D4,$dff096		;stop this channel (DMAcon)
	IFNE OPTM_DMA_WAIT
		MOVE.L	$dff004,DMAoffpos-DB(A6)	;time-stamp the stop | OPTM
		OPT_OFFPER			;its period sets the wait | OPTM
	IFEQ OPTM_DMA_IRQ
		ST	DMAoffpend-DB(A6)		;_StartDMA must wait | OPTM
	ELSE
		OR.W	D4,DMAoffmsk-DB(A6)		;stopped channels: wait, latch | OPTM
	ENDC
	ENDC
	IFNE SYNTH
		MOVE.L	D0,trk_synthptr(A5)		;D0 = 0 | OPTM
		MOVE.B	D0,trk_synthtype(A5)	;| OPTM
	ENDC
		SUBQ.B	#1,D1
	IFNE HOLD
		MOVE.B	D0,trk_fadespd(A5)		;no fade yet.. | OPTM
		MOVE.B	trk_initdecay(A5),trk_decay(A5) ;set decay
	ENDC
		MOVE.W	D0,trk_vibroffs(A5)		;CLR viBRAto/tremolo offset | OPTM
		OR.W	D4,DMAonmsk-DB(A6)
		OPT_NOTEPER				;| OPTM
		RTS
	IFNE SYNTH
	; -------- OPTM: hybrid instrument from the table, D0 = 0 ----------------
	; = _PlayNote + handleSynthnote with the waveform 0 sample precalculated.
		.pnt_hyb:
		ADD.B	msng_playtransp(A4),D1	;ADD play tranSPose
		ADD.B	inst_strans(A3),D1		;AND instr. tranSPose
		MOVEQ	#0,D4
		BSET	D7,D4			;D4 is mask for this channel
	IFNE OPT_NB_ON
		BTST	D7,DMAprestop-DB(A6)	;stopped by OPTM_NOTE_BATCH? | OPTM
		BNE.S	.pnt_hybnostp		;yes: don't stop it again | OPTM
	ENDC
		MOVE.W	D4,$dff096		;stop this channel (DMAcon)
	IFNE OPTM_DMA_WAIT
		MOVE.L	$dff004,DMAoffpos-DB(A6)	;time-stamp the stop | OPTM
		OPT_OFFPER			;its period sets the wait | OPTM
	IFEQ OPTM_DMA_IRQ
		ST	DMAoffpend-DB(A6)		;_StartDMA must wait | OPTM
	ELSE
		OR.W	D4,DMAoffmsk-DB(A6)		;stopped channels: wait, latch | OPTM
	ENDC
	ENDC
	IFNE OPT_NB_ON
		.pnt_hybnostp:
	ENDC
		SUBQ.B	#1,D1
	IFNE HOLD
		MOVE.B	D0,trk_fadespd(A5)		;no fade yet.. | OPTM
		MOVE.B	trk_initdecay(A5),trk_decay(A5) ;set decay
	ENDC
		MOVE.W	D0,trk_vibroffs(A5)		;CLR viBRAto/tremolo offset | OPTM
		OR.W	D4,DMAonmsk-DB(A6)
		MOVE.B	D1,trk_prevnote2(A5)
		ST	trk_synthtype(A5)		;hybrid
		MOVEA.L	mmd_smplarr(A2),A1
		ADD.W	D3,D3
		ADD.W	D3,D3
		MOVE.L	0(A1,D3.W),D3		;synth instrument | OPTM
		MOVE.L	D3,trk_synthptr(A5)
		OPT_NOTEPER				;| OPTM
		OPT_HSN2	D3			;| OPTM
		RTS
	; -------- OPTM: synth instrument (type -1), D0 = $7FFFFFFF ------------
	; = _PlayNote + handleSynthnote\.hSn_nossn. D5 = synth instrument.
		.pnt_syn:
		ADD.B	msng_playtransp(A4),D1	;ADD play tranSPose
		ADD.B	inst_strans(A3),D1		;AND instr. tranSPose
		MOVEQ	#0,D4
		BSET	D7,D4			;D4 is mask for this channel
		TST.B	trk_synthtype(A5)
		BGT.S	.pnt_synnostp		;prev. synth: DMA keeps running
	IFNE OPT_NB_ON
		BTST	D7,DMAprestop-DB(A6)	;stopped by OPTM_NOTE_BATCH? | OPTM
		BNE.S	.pnt_synnostp		;yes: don't stop it again | OPTM
	ENDC
		MOVE.W	D4,$dff096		;stop this channel (DMAcon)
	IFNE OPTM_DMA_WAIT
		MOVE.L	$dff004,DMAoffpos-DB(A6)	;time-stamp the stop | OPTM
		OPT_OFFPER			;its period sets the wait | OPTM
	IFEQ OPTM_DMA_IRQ
		ST	DMAoffpend-DB(A6)		;_StartDMA must wait | OPTM
	ELSE
		OR.W	D4,DMAoffmsk-DB(A6)		;stopped channels: wait, latch | OPTM
	ENDC
	ENDC
		.pnt_synnostp:
		MOVEQ	#0,D0			;| OPTM
		SUBQ.B	#1,D1
	IFNE HOLD
		MOVE.B	D0,trk_fadespd(A5)		;no fade yet.. | OPTM
		MOVE.B	trk_initdecay(A5),trk_decay(A5) ;set decay
	ENDC
		MOVE.W	D0,trk_vibroffs(A5)		;CLR viBRAto/tremolo offset | OPTM
		OR.W	D4,DMAonmsk-DB(A6)
		MOVE.B	D1,trk_prevnote2(A5)
		MOVE.B	#1,trk_synthtype(A5)
		MOVEA.L	mmd_smplarr(A2),A1
		ADD.W	D3,D3
		ADD.W	D3,D3
		MOVE.L	0(A1,D3.W),D5		;synth instrument (D5 as before) | OPTM
		MOVE.L	D5,trk_synthptr(A5)
		LEA	_periodtable+32-DB(A6),A1
		MOVE.B	trk_finetune(A5),D2		;finetune value
		ADD.B	D2,D2
		ADD.B	D2,D2			;multiple by 4...
		EXT.W	D2			;extend
		MOVEA.L	0(A1,D2.W),A1		;period table ADDress
		SUBA.W	#48,A1
		MOVE.L	A1,trk_periodtbl(A5)	;save table ptr for synth periods
		ADD.W	D1,D1
		MOVE.W	0(A1,D1.W),trk_prevper(A5)	;| OPTM
		MOVE.L	D0,trk_sampleptr(A5)	;| OPTM
		OPT_HSN2	D5			;| OPTM
		RTS
	ENDC
	ENDC

		handlenonstdout: RTS
	IFNE OPT_NB_ON*(1-SYNTH)
OPT_PNSLOW	EQU	_PlayNote\.pnt_slow	;OPTM_NOTE_BATCH pass 3 entry | OPTM
	ENDC

	IFNE OPT_NB_ON*(SYNTH|CHECK)
; -------- NoteStopPred: will _PlayNote stop this channel? | OPTM -------
; For OPTM_NOTE_BATCH pass 1: a note (trk_fxtype 0) that takes the normal
; code of _PlayNote (not in the table). Same tests up to its DMA stop: yes
; if an instrument is set (CHECK: it exists; SYNTH: not synth after synth).
; A5 = track (0-3), A2 = module, A6 = DB.
; Out: D0 = 0 (Z) no stop, else D0 = 1 (NZ). Trashes A0. | OPTM
NoteStopPred:
		MOVE.L	trk_previnstra(A5),D0	; | OPTM
		BEQ.S	.nsp_no			;no instrument: _PlayNote returns | OPTM
		MOVEQ	#0,D0			; | OPTM
		MOVE.B	trk_previnstr(A5),D0	; | OPTM
		ADD.W	D0,D0			; | OPTM
		ADD.W	D0,D0			;instr. num << 2 | OPTM
		MOVEA.L	mmd_smplarr(A2),A0		; | OPTM
		MOVE.L	0(A0,D0.W),D0		;ADDress of instrument (D5) | OPTM
	IFNE CHECK
		BEQ.S	.nsp_no			;none: _PlayNote returns | OPTM
	ENDC
	IFNE SYNTH
		BEQ.S	.nsp_yes			;none: stopped (.StpDMA) | OPTM
		TST.B	trk_synthtype(A5)		; | OPTM
		BLE.S	.nsp_yes			;prev. type = sample/hybrid | OPTM
		MOVEA.L	D0,A0			; | OPTM
		CMP.W	#-1,4(A0)			;type == SYNTHETIC?? | OPTM
		BEQ.S	.nsp_no			;synth after synth: keeps running | OPTM
	ENDC
		.nsp_yes:
		MOVEQ	#1,D0			;stopped (NZ) | OPTM
		RTS	; | OPTM
		.nsp_no:
		MOVEQ	#0,D0			;not stopped (Z) | OPTM
		RTS	; | OPTM
	ENDC

	IFNE SYNTH

; -------- TRIGGER SYNTH NOTE, CLEAR PARAMETERS --------------------------
handleSynthnote:
		MOVE.B	D1,trk_prevnote2(A5)
		MOVE.L	A0,trk_synthptr(A5)
		CMP.W	#-2,4(A0)			;HYBRID??
		BNE.S	.hSn_nossn
		ST	trk_synthtype(A5)
		MOVEA.L	278(A0),A0		;yep, get the waveform pointer
		BRA.W	_PlayNote\.tlwtst0		;go AND play it
		.hSn_nossn:
		MOVE.B	#1,trk_synthtype(A5)
		LEA	_periodtable+32-DB(A6),A1
		MOVE.B	trk_finetune(A5),D0		;finetune value
		ADD.B	D0,D0
		ADD.B	D0,D0			;multiple by 4...
		EXT.W	D0			;extend
		MOVEA.L	0(A1,D0.W),A1		;period table ADDress
		SUBa.W	#48,A1
		MOVE.L	A1,trk_periodtbl(A5)	;save table ptr for synth periods
		ADD.W	D1,D1
		MOVE.W	0(A1,D1.W),D1
		MOVE.W	D1,trk_prevper(A5)
		CLR.L	trk_sampleptr(A5)
		.hSn2:
		LEA	trk_arpgoffs(A5),A1
		CLR.L	(A1)+
		CLR.L	(A1)+
		BTST	#0,trk_miscflags(A5)
		BNE.S	.hSn_cmdE			;cmd E given, don't cLEAr trk_wfcmd!
		CLR.W	(A1)
		.hSn_cmdE:
		ADDQ.L	#2,A1
		CLR.W	(A1)+
		CLR.L	(A1)+
		CLR.L	(A1)+
		CLR.L	(A1)+
		MOVE.L	#sinetable,(A1)+
		CLR.W	(A1)+
		MOVEA.L	trk_synthptr(A5),A0
		MOVE.W	18(A0),(A1)+
		CLR.B	(A1)
		MOVEQ	#64,D4
		RTS

synth_start:
		MOVE.W	trk_prevper(A5),D5
		.Synth_start2:
	IFNE FASTDOFX
synth_startD5	EQU	*			;entry with D5 = trk_prevper | OPTM
	ENDC
	IFEQ OPT_SYNA3
		MOVE.L	A3,-(SP)			;D0 = SynthPtr
		MOVE.L	D0,A0
		MOVEA.L	trk_audioaddr(A5),A3	;audio channel base ADDress
	ELSE
		MOVE.L	D0,A0			;D0 = SynthPtr (OPTM_SYNTH_NOA3: A3 not used) | OPTM
	ENDC
	; -------- SYNTHSOUND VOLUME SEQUENCE HANDLING ---------------------------
		SUBQ.B	#1,trk_volxcnt(A5)		;decrease execute counter..
		BGT.W	.Synth_wftbl		;not 0...go to waveform
		MOVE.B	trk_initvolxspd(A5),trk_volxcnt(A5) ;reset counter
		MOVE.B	trk_volchgspd(A5),D0	;volume change??
		BEQ.S	.Synth_nochgvol		;no.
		ADD.B	trk_synvol(A5),D0		;ADD previous volume
		BPL.S	.Synth_voln2l		;not negative
		MOVEQ	#0,D0			;was negative => 0
		.Synth_voln2l:
		CMP.B	#$40,D0			;too high??
		BLE.S	.Synth_voln2h		;not 2 high.
		MOVEQ	#$40,D0			;was 2 high => 64
		.Synth_voln2h:
		MOVE.B	D0,trk_synvol(A5)		;remember new...
		.Synth_nochgvol:
		MOVE.L	trk_envptr(A5),D1		;envelope pointer
		BEQ.S	.Synth_novolenv
		MOVEA.L	D1,A1
		MOVE.B	(A1)+,D0
		ADD.B	#128,D0
		LSR.B	#2,D0
		MOVE.B	D0,trk_synvol(A5)
		ADDQ.B	#1,trk_envcount(A5)
		BPL.S	.Synth_endenv
		CLR.B	trk_envcount(A5)
		MOVE.L	trk_envrestart(A5),A1
		.Synth_endenv:
		MOVE.L	A1,trk_envptr(A5)
		.Synth_novolenv:
		MOVE.W	trk_volcmd(A5),D0		;get table position ptr
		TST.B	trk_volwait(A5)		;WAI(t) active
		BEQ.S	.Synth_getvolcmd		;no
		SUBQ.B	#1,trk_volwait(A5)		;yep, decr wait ctr
		BLE.S	.Synth_getvolcmd		;0 => continue
		BRA.W	.Synth_wftbl		;> 0 => still wait
		.Synth_inccnt:
		ADDQ.B	#1,D0
		.Synth_getvolcmd:
		ADDQ.B	#1,D0			;advance pointer
		MOVE.B	21(A0,D0.W),D1		;get commAND
		BMI.S	.Synth_cmd		;negative = commAND
		MOVE.B	D1,trk_synvol(A5)		;set synthvol
		BRA.W	.Synth_endvol		;end of volume executing
		.Synth_cmd:
		AND.W	#$000f,D1
		ADD.B	D1,D1
		MOVE.W	.Synth_vtbl(PC,D1.W),D1
		JMP	.Syv(PC,D1.W)
		.Synth_vtbl:
		DC.W	.Syv_f0-.Syv,.Syv_f1-.Syv,.Syv_f2-.Syv,.Syv_f3-.Syv
		DC.W	.Syv_f4-.Syv,.Syv_f5-.Syv,.Syv_f6-.Syv
		DC.W	.Synth_endvol-.Syv,.Synth_endvol-.Syv,.Synth_endvol-.Syv
		DC.W	.Syv_fa-.Syv,.Syv_ff-.Syv,.Synth_endvol-.Syv
		DC.W	.Synth_endvol-.Syv,.Syv_fe-.Syv,.Syv_ff-.Syv
	; -------- VOLUME SEQUENCE COMMANDS --------------------------------------
		.Syv:
		.Syv_fe:
		MOVE.B	22(A0,D0.W),D0		;JMP
		BRA.S	.Synth_getvolcmd
		.Syv_f0:
		MOVE.B	22(A0,D0.W),trk_initvolxspd(A5) ;change volume ex. SPeed
		BRA.S	.Synth_inccnt
		.Syv_f1:
		MOVE.B	22(A0,D0.W),trk_volwait(A5)	;WAI(t)
		ADDQ.B	#1,D0
		BRA.S	.Synth_endvol
		.Syv_f3:
		MOVE.B	22(A0,D0.W),trk_volchgspd(A5)	;set volume slide up
		BRA.S	.Synth_inccnt
		.Syv_f2:
		MOVE.B	22(A0,D0.W),D1
		NEG.B	D1
		MOVE.B	D1,trk_volchgspd(A5)	;set volume slide down
		BRA.S	.Synth_inccnt
		.Syv_fa:
		MOVE.B	22(A0,D0.W),trk_wfcmd+1(A5)	;JWS (jump wform sequence)
		CLR.B	trk_wfwait(A5)
		BRA.S	.Synth_inccnt
		.Syv_f4:
		MOVE.B	22(A0,D0.W),D1
		BSR.S	.Synth_getwf
		CLR.L	trk_envrestart(A5)
		.Syv_f4end:
		MOVE.L	A1,trk_envptr(A5)
		CLR.B	trk_envcount(A5)
		BRA.W	.Synth_inccnt
		.Syv_f5:
		MOVE.B	22(A0,D0.W),D1
		BSR.S	.Synth_getwf
		MOVE.L	A1,trk_envrestart(A5)
		BRA.S	.Syv_f4end
		.Syv_f6:
		CLR.L	trk_envptr(A5)
		BRA.W	.Synth_getvolcmd
		.Synth_getwf:
		EXT.W	D1			;D1 = wform number, returns ptr in A1
		ADD.W	D1,D1			;create index
		ADD.W	D1,D1
		LEA	278(A0),A1
		ADDA.W	D1,A1
		MOVEA.L	(A1),A1			;get wform ADDress
		ADDQ.L	#2,A1			;skip length
		RTS
		.Syv_ff:
		SUBQ.B	#1,D0
		.Synth_endvol:
		MOVE.W	D0,trk_volcmd(A5)
		.Synth_wftbl:
		MOVEQ	#0,D0
		MOVE.B	trk_synvol(A5),D0
		MOVEQ	#0,D1
		MOVE.B	trk_prevvol(A5),D1
	IFNE OPT_SYN64
	; -------- OPTM_SYNTH_VOL64: one of the two volumes is 64 (full): (64 * v) >> 6
	; = v, no MULU. Same D0, D1 and trk_tempvol as below. | OPTM
		CMP.B	#64,D0			;synth volume 64? | OPTM
		BEQ.S	.Synth_tv64		;then the note volume (in D1) | OPTM
		CMP.B	#64,D1			;note volume 64? | OPTM
		BNE.S	.Synth_tvmul			; | OPTM
		MOVE.W	D0,D1			;then the synth volume | OPTM
		BRA.S	.Synth_tv64			; | OPTM
		.Synth_tvmul:
	ENDC
		MULU	D0,D1
		ASR.W	#6,D1
	IFNE OPT_SYN64
		.Synth_tv64:
	ENDC
		MOVE.B	D1,trk_tempvol(A5)
	IFNE OPT_STVOL
		MOVE.B	D1,D4			;tempvol for OPT_UPDF (D4 is free at all callers) | OPTM
	ENDC
		ADDA.W	#158,A0
	; -------- SYNTHSOUND WAVEFORM SEQUENCE HANDLING -------------------------
		SUBQ.B	#1,trk_wfxcnt(A5)			;decr. wf SPeed counter
		BGT.W	.Synth_arpeggio			;not yet...
		MOVE.B	trk_initwfxspd(A5),trk_wfxcnt(A5)	;restore SPeed counter
		MOVE.W	trk_wfcmd(A5),D0			;get table pos offset
		MOVE.W	trk_wfchgspd(A5),D1			;CHU/CHD ??
		BEQ.S	.Synth_TSTwfwai			;0 = no change
		.Wytanwet:
		ADD.W	trk_perchg(A5),D1			;ADD value to current change
		MOVE.W	D1,trk_perchg(A5)			;remember amount of change
		.Synth_TSTwfwai:
		TST.B	trk_wfwait(A5)			;WAI ??
		BEQ.S	.Synth_getwfcmd			;not waiting...
		SUBQ.B	#1,trk_wfwait(A5)			;decr wait counter
		BEQ.S	.Synth_getwfcmd			;waiting finished
		BRA.W	.Synth_arpeggio			;still sleep...
		.Synth_incwfc:
		ADDQ.B	#1,D0
		.Synth_getwfcmd:
		ADDQ.B	#1,D0				;advance position counter
		MOVE.B	-9(A0,D0.W),D1			;get commAND
		BMI.S	.Synth_wfcmd			;negative = commAND
		EXT.W	D1
		ADD.W	D1,D1
		ADD.W	D1,D1
		MOVEA.L	120(A0,D1.W),A1
	IFEQ OPT_SYNA3
		MOVE.W	(A1)+,ac_len(A3)			;push waveform length
		MOVE.L	A1,ac_ptr(A3)			;AND the new pointer
	ELSE
	; -------- OPTM_SYNTH_NOA3: the only use of the audio channel address:
	; A2 borrowed (D1 is reloaded before its next use) | OPTM
		MOVE.L	A2,D1			;(module) | OPTM
		MOVEA.L	trk_audioaddr(A5),A2	;audio channel base ADDress | OPTM
		MOVE.W	(A1)+,ac_len(A2)		;push waveform length | OPTM
		MOVE.L	A1,ac_ptr(A2)		;AND the new pointer | OPTM
		MOVEA.L	D1,A2			; | OPTM
	ENDC
		BRA.W	.Synth_wfend			;no new commANDs now...
		.Synth_wfcmd:
		AND.W	#$000f,D1				;get the right nibble
		ADD.B	D1,D1				;* 2
		MOVE.W	.Synth_wfctbl(PC,D1.W),D1
		JMP	.Syw(PC,D1.W)			;jump to commAND
		.Synth_wfctbl:
		DC.W	.Syw_f0-.Syw,.Syw_f1-.Syw,.Syw_f2-.Syw,.Syw_f3-.Syw,.Syw_f4-.Syw
		DC.W	.Syw_f5-.Syw,.Syw_f6-.Syw,.Syw_f7-.Syw,.Synth_wfend-.Syw
		DC.W	.Synth_wfend-.Syw,.Syw_fa-.Syw,.Syw_ff-.Syw
		DC.W	.Syw_fc-.Syw,.Synth_getwfcmd-.Syw,.Syw_fe-.Syw,.Syw_ff-.Syw
	; -------- WAVEFORM SEQUENCE COMMANDS ------------------------------------
		.Syw:
		.Syw_f7:
		MOVE.B	-8(A0,D0.W),D1
		EXT.W	D1
		ADD.W	D1,D1
		ADD.W	D1,D1
		MOVEA.L	120(A0,D1.W),A1
		ADDQ.L	#2,A1
		MOVE.L	A1,trk_synvibwf(A5)
		BRA.S	.Synth_incwfc
		.Syw_fe:
		MOVE.B	-8(A0,D0.W),D0			;jump (JMP)
		BRA.S	.Synth_getwfcmd
		.Syw_fc:
		MOVE.W	D0,trk_arpsoffs(A5)			;new arpeggio begin
		MOVE.W	D0,trk_arpgoffs(A5)
		.Synth_findare:
		ADDQ.B	#1,D0
		TST.B	-9(A0,D0.W)
		BPL.S	.Synth_findare
		BRA.S	.Synth_getwfcmd
		.Syw_f0:
		MOVE.B	-8(A0,D0.W),trk_initwfxspd(A5)	;new waveform SPeed
		BRA	.Synth_incwfc
		.Syw_f1:
		MOVE.B	-8(A0,D0.W),trk_wfwait(A5)		;wait waveform
		ADDQ.B	#1,D0
		BRA.S	.Synth_wfend
		.Syw_f4:
		MOVE.B	-8(A0,D0.W),trk_synvibdep+1(A5)	;set viBRAto depth
		BRA.W	.Synth_incwfc
		.Syw_f5:
		MOVE.B	-8(A0,D0.W),trk_synthvibspd+1(A5)	;set viBRAto SPeed
		ADDQ.B	#1,trk_synthvibspd+1(A5)
		BRA.W	.Synth_incwfc
		.Syw_f2:
		MOVEQ	#0,D1				;set slide down
		MOVE.B	-8(A0,D0.W),D1
		.Synth_setsld:
		MOVE.W	D1,trk_wfchgspd(A5)
		BRA.W	.Synth_incwfc
		.Syw_f3:
		MOVE.B	-8(A0,D0.W),D1			;set slide up
		NEG.B	D1
		EXT.W	D1
		BRA.S	.Synth_setsld
		.Syw_f6:
		CLR.W	trk_perchg(A5)			;reset period
		MOVE.W	trk_prevper(A5),D5
		BRA.W	.Synth_getwfcmd
		.Syw_fa:
		MOVE.B	-8(A0,D0.W),trk_volcmd+1(A5)		;JVS (jump volume sequence)
		CLR.B	trk_volwait(A5)
		BRA.W	.Synth_incwfc
		.Syw_ff:
		SUBQ.B	#1,D0				;pointer = END - 1
		.Synth_wfend:
		MOVE.W	D0,trk_wfcmd(A5)
	; -------- HANDLE SYNTHSOUND ARPEGGIO ------------------------------------
		.Synth_arpeggio:
		MOVE.W	trk_arpgoffs(A5),D0
		BEQ.S	.Synth_viBRAto
		MOVEQ	#0,D1
		MOVE.B	-8(A0,D0.W),D1
		ADD.B	trk_prevnote2(A5),D1
		MOVEA.L	trk_periodtbl(A5),A1	;get period table
		ADD.W	D1,D1
		MOVE.W	0(A1,D1.W),D5
		ADDQ.B	#1,D0
		TST.B	-8(A0,D0.W)
		BPL.S	.Synth_noarpres
		MOVE.W	trk_arpsoffs(A5),D0
		.Synth_noarpres:
		MOVE.W	D0,trk_arpgoffs(A5)
	; -------- HANDLE SYNTHSOUND VIBRATO -------------------------------------
		.Synth_viBRAto:
		MOVE.W	trk_synvibdep(A5),D1	;get viBRAto depth
		BEQ.S	.Synth_RTS		;0 => no viBRAto
		MOVE.W	trk_synviboffs(A5),D0	;get offset
		LSR.W	#4,D0			;/ 16
		AND.W	#$1f,D0			;sinetable offset (0-31)
		MOVEA.L	trk_synvibwf(A5),A0
		MOVE.B	0(A0,D0.W),D0		;get a byte
		EXT.W	D0			;to word
		MULS	D1,D0			;amplify (* depth)
		ASR.W	#8,D0			;AND divide by 64
		ADD.W	D0,D5			;ADD viBRAto...
		MOVE.W	trk_synthvibspd(A5),D0	;viBRAto SPeed
		ADD.W	D0,trk_synviboffs(A5)	;ADD to offset
		.Synth_RTS:
		ADD.W	trk_perchg(A5),D5
		CMP.W	#113,D5			;overflow??
		BGE.S	.Synth_pern2h
		MOVEQ	#113,D5			;clamp period (was D1: never applied)
		.Synth_pern2h:
	IFNE OPTM_DMA_WAIT
		MOVE.W	D5,trk_newper(A5)		;for the wait at the next DMA stop | OPTM
	ENDC
	IFEQ OPT_SYNA3
		MOVE.L	(SP)+,A3
	ENDC
		RTS
	ENDC

sinetable:	DC.B	0,25,49,71,90,106,117,125,127,125,117,106,90,71,49
		DC.B	25,0,-25,-49,-71,-90,-106,-117,-125,-127,-125,-117
		DC.B	-106,-90,-71,-49,-25,0
		EVEN
	IFNE OPTM_NO_DIVU
mod3tab:	REPT	86			;i mod 3, i = 0..255 | OPTM
		DC.B	0,1,2
		ENDR
div3tab:	;i / 3, i = 0..255 | OPTM
OPTDIV3	SET	0
		REPT	86
		DC.B	OPTDIV3,OPTDIV3,OPTDIV3
OPTDIV3	SET	OPTDIV3+1
		ENDR
		EVEN
	ENDC
	IFNE OPT_NB_WRAP
; -------- OPTM_NOTE_WRAP: x = note + play transpose + instr. transpose (byte)
; -> byte offset in the period table, as _PlayNote computes it: s = x - 1,
; while s < 0: s + 12, if s > 62: s - 12 (once), offset = s * 2. | OPTM
notewrap:
OPTNWX	SET	0	; | OPTM
		REPT	256	; | OPTM
OPTNWS	SET	(OPTNWX-1)&255	; | OPTM
	IFGE OPTNWS-128
OPTNWS	SET	OPTNWS-256			;negative byte: octaves up | OPTM
OPTNWS	SET	OPTNWS+12*((11-OPTNWS)/12)	; | OPTM
	ENDC
	IFGT OPTNWS-62
OPTNWS	SET	OPTNWS-12			;too high: one octave down | OPTM
	ENDC
		DC.B	(OPTNWS*2)&255	; | OPTM
OPTNWX	SET	OPTNWX+1	; | OPTM
		ENDR
	ENDC

; OPTM_PREFX_FAST: fast DoPreFXLoop used (4 tracks unrolled, MMD1/2) | OPTM
OPT_PREFX_ON	EQU	OPTM_PREFX_FAST*OPTM_UNROLL_TRACKS*OPTM_CACHE_ROW_PTRS*(1-SKIP_TO_NEXT)
; OPTM_ROW_FAST (15a), PREFX_MASK (15b), ADV_FAST (15c), ROW_PREP (15d), IREC_STRANS
; (15e): on when the optimizations they build on are on | OPTM
OPT_ROWF	EQU	OPTM_ROW_FAST*OPT_PREFX_ON*OPTM_ROW_CURSOR*OPTM_RDTRK_FAST
OPT_PFXM	EQU	OPTM_PREFX_MASK*OPT_PREFX_ON
OPT_ADVF	EQU	OPTM_ADV_FAST*OPTM_ROW_CURSOR
OPT_PREP	EQU	OPTM_ROW_PREP*OPTM_ROW_CURSOR*(1-HOLD)
OPT_STRANS	EQU	OPTM_IREC_STRANS*OPTM_RDTRK_FAST
	IFNE OPT_PFXM
; OPTM_PREFX_MASK: bit n set = command n has work in DoPreFX (see its .f_table,
; keep both in sync). 08 only sets hold/decay (HOLD=1). 0E is the volume
; command too when SYNTH=0. | OPTM
PFXMASK	EQU	(1<<$03)|(HOLD<<$08)|(1<<$09)|(1<<$0B)|(1<<$0C)|(1<<$0E)|(1<<$0F)|(1<<$15)|(1<<$16)|(1<<$19)|(1<<$1C)|(1<<$1D)|(1<<$1E)|(1<<$1F)
	ENDC
; OPTM_FX_ROWOK: the 4-track row code tells DoFX that its fast path holds | OPTM
OPT_FXROWOK	EQU	OPTM_FX_ROWOK*FASTDOFX*OPT_PREFX_ON
; OPTM_FX_LIVE (18a): DoFX effect ticks read only the command pages with work | OPTM
OPT_FXLIVE	EQU	OPTM_FX_LIVE*OPT_FXDEAD			; | OPTM
; OPTM_ROW_DOFX (18b): ADV_FAST's next line of 4 tracks enters DoFX at its row entry | OPTM
OPT_ROWDFX	EQU	OPTM_ROW_DOFX*FASTDOFX*OPT_ADVF			; | OPTM
	IFNE OPT_ROWDFX*HOLD
; -------- OPTM_ROW_DOFX: hold check of one track inline in _IntHandler (as
; OPT_HOLDCHK, which is defined after it), \1 = track #, A3 = next row,
; D3 = tempo2. | OPTM
OPT_HOLDCHKI:	MACRO
		TST.B	t03d+\1*T03SZ+trk_noteoffcnt-DB(A6)	;hold?? | OPTM
		BMI.S	.hi_end\@			;no. | OPTM
		MOVE.B	4*\1(A3),D1		;get the 1st byte.. | OPTM
		BNE.S	.hi_note\@			; | OPTM
		MOVE.B	4*\1+1(A3),D0			; | OPTM
		AND.B	#$3F,D0			; | OPTM
		BEQ.S	.hi_end\@			;don't hold | OPTM
		BRA.S	.hi_add\@			; | OPTM
		.hi_note\@:
		AND.B	#$7f,D1			;note?? | OPTM
		BEQ.S	.hi_add\@			;no, cont hold.. | OPTM
		MOVE.B	4*\1+2(A3),D1			; | OPTM
		SUBQ.B	#3,D1			;is there commAND 3 (slide) | OPTM
		BNE.S	.hi_end\@			;no -> end holding | OPTM
		.hi_add\@:
		ADD.B	D3,t03d+\1*T03SZ+trk_noteoffcnt-DB(A6)	;continue holding... | OPTM
		.hi_end\@:
		ENDM
	ENDC
; -------- OPTM_ROW_PAGE1, OPTM_PFX_HOLD, OPTM_ROW_ROWOK, OPTM_ROW_FAST3: on
; when what they build on is on (17b, 17c, 17d, 17g) | OPTM
OPT_RFP1	EQU	OPTM_ROW_PAGE1*OPT_ROWF*OPT_PFXM	;15a: page 1 inline | OPTM
OPT_PFX8	EQU	OPTM_PFX_HOLD*OPT_PFXM*HOLD		;15b: 08 inline | OPTM
OPT_RFOK	EQU	OPTM_ROW_ROWOK*OPT_ROWF*OPT_FXROWOK	;15a rows: 14b | OPTM
OPT_RF3	EQU	OPTM_ROW_FAST3*OPT_ROWF*OPT_PFXM	;15a for 1-3 tracks | OPTM

	IFNE OPTM_UNROLL_TRACKS
; -------- OPTM_UNROLL_TRACKS: one track of the loops below, \1 = track # --
; _IntHandler read notes (was .plr_loop0), A3 = note data, D5 = MMD1 flag | OPTM
	IFNE OPTM_RDTRK_FAST
; -------- OPTM_RDTRK_FAST: D0 = note zero extended, instrument tested first.
; Instrument: one MOVE.L writes soffset = 0, miscflags = 0 AND currnote, one
; MOVE.L from irec writes inithold, initdecay, (stransp), finetune. | OPTM
OPT_RDTRK:	MACRO
		LEA	t03d+\1*T03SZ-DB(A6),A5	;this track's struct | OPTM
		MOVEQ	#0,D0			;note, zero extended | OPTM
	IFNE PLAYMMD0
		TST.B	D5
		BNE.S	.rf_mmd1\@
		MOVEQ	#0,D3
		MOVE.B	(A3)+,D0
		MOVE.B	(A3),D3
		ADDQ.L	#2,A3
		LSR.B	#4,D3
		BCLR	#7,D0
		BEQ.S	.rf_bseti4\@
		BSET	#4,D3
		.rf_bseti4\@:
		BCLR	#6,D0
		BEQ.S	.rf_bseti5\@
		BSET	#5,D3
		.rf_bseti5\@:
		AND.W	#$3F,D3			;(Z: no instrument) | OPTM
		BRA.S	.rf_gotins\@
		.rf_mmd1\@:
	ENDC
		MOVE.B	(A3)+,D0			;get the number of this note | OPTM
		BPL.S	.rf_nothinote\@
		MOVEQ	#0,D0
		.rf_nothinote\@:
		MOVEQ	#$3F,D3
		AND.B	(A3),D3			;instrument number | OPTM
		ADDQ.L	#3,A3			;adv. to next track (CCR kept) | OPTM
		.rf_gotins\@:
		BNE.S	.rf_inst\@
		MOVE.B	D0,trk_currnote(A5)		;no instrument: note only | OPTM
		BEQ.S	.rf_end\@
		MOVE.B	D0,(A5)
		BRA.S	.rf_end\@
		.rf_inst\@:
		MOVE.L	D0,trk_soffset(A5)		;soffset=0 miscflags=0 currnote | OPTM
		BEQ.S	.rf_nonote\@
		MOVE.B	D0,(A5)			;prevnote | OPTM
		.rf_nonote\@:
	IFNE INSTR_TRACKING
		MOVE.B	D3,MED_TRK_0_INST+2*\1-DB(A6)	;TRACK INSTR# | OPTM
		MOVE.B	D0,MED_TRK_0_INST+2*\1+1-DB(A6)	;TRACK NOTE | OPTM
	ENDC
		SUBQ.B	#1,D3
		MOVE.B	D3,trk_previnstr(A5)	;remember instr. number! | OPTM
		ASL.W	#3,D3
		LEA	0(A4,D3.W),A0		;A0 contains now ADDress of it | OPTM
		MOVE.L	A0,trk_previnstra(A5)
		MOVE.B	inst_svol(A0),trk_prevvol(A5)	;vol of this instr | OPTM
		LEA	irec-DB(A6),A1
		ADDA.W	D3,A1			;this instrument's record | OPTM
	IFEQ OPT_STRANS
		MOVE.L	(A1)+,trk_inithold(A5)	;hold, decay, -, finetune | OPTM
		MOVE.B	inst_strans(A0),trk_stransp(A5)	;(over the -) | OPTM
	ELSE
		MOVE.L	(A1)+,trk_inithold(A5)	;hold, decay, transpose, finetune | OPTM
	ENDC
		MOVE.B	(A1),trk_outputdev(A5)	;output dev | OPTM
		.rf_end\@:
		ENDM
	ELSE
OPT_RDTRK:	MACRO
		LEA	t03d+\1*T03SZ-DB(A6),A5	;this track's struct | OPTM
		MOVEQ	#0,D3
	IFNE PLAYMMD0
		TST.B	D5
		BNE.S	.plr_mmd1_1\@
		MOVE.B	(A3)+,D0
		MOVE.B	(A3),D3
		ADDQ.L	#2,A3
		LSR.B	#4,D3
		BCLR	#7,D0
		BEQ.S	.plr_bseti4\@
		BSET	#4,D3
		.plr_bseti4\@:
		BCLR	#6,D0
		BEQ.S	.plr_bseti5\@
		BSET	#5,D3
		.plr_bseti5\@:
		MOVE.B	D0,trk_currnote(A5)
		BEQ.S	.plr_nngok\@
		MOVE.B	D0,(A5)
		BRA.S	.plr_nngok\@
		.plr_mmd1_1\@:
	ENDC
		MOVE.B	(A3)+,D0			;get the number of this note
		BPL.S	.plr_nothinote\@
		MOVEQ	#0,D0
		.plr_nothinote\@:
		MOVE.B	D0,trk_currnote(A5)
		BEQ.S	.plr_nosetprevn\@
		MOVE.B	D0,(A5)
		.plr_nosetprevn\@:
		MOVE.B	(A3),D3			;instrument number
		ADDQ.L	#3,A3			;adv. to next track
		.plr_nngok\@:
		AND.W	#$3F,D3
		BEQ.S	.noinstnum\@
	IFNE INSTR_TRACKING
		MOVE.B	D3,MED_TRK_0_INST+2*\1-DB(A6)	;TRACK INSTR# | OPTM
		MOVE.B	D0,MED_TRK_0_INST+2*\1+1-DB(A6)	;TRACK NOTE | OPTM
	ENDC
		SUBQ.B	#1,D3
		MOVE.B	D3,trk_previnstr(A5)	;remember instr. number!
		MOVE.W	D3,D0
		ASL.W	#3,D3
		LEA	0(A4,D3.W),A0		;A0 contains now ADDress of it
		MOVE.L	A0,trk_previnstra(A5)
		MOVE.B	inst_svol(A0),trk_prevvol(A5)	;vol of this instr
		MOVE.B	inst_strans(A0),trk_stransp(A5)
		LEA	holdvals-DB(A6),A0
		ADDA.W	D0,A0
	IFNE HOLD
		MOVE.B	(A0),trk_inithold(A5)	;hold
		MOVE.B	63(A0),trk_initdecay(A5)	;decay
	ENDC
		MOVE.B	2*63(A0),trk_finetune(A5)	;finetune
		MOVE.B	6*63(A0),trk_outputdev(A5)	;output dev
		CLR.W	trk_soffset(A5)		;sample offset
		CLR.B	trk_miscflags(A5)		;misc.
		.noinstnum\@:
		ENDM
	ENDC
	IFNE OPT_ROWF
; -------- OPTM_ROW_FAST: read the notes of track \1, A3 = row (MMD1/2),
; A1 = irec. Same values as OPT_RDTRK; fixed offsets from the row (A3 is not
; moved) and A6-relative track fields (no LEA). | OPTM
OPT_RDTRKF:	MACRO
		MOVEQ	#0,D0			;note, zero extended | OPTM
		MOVE.B	4*\1(A3),D0		;get the number of this note | OPTM
		BPL.S	.rg_nothi\@
		MOVEQ	#0,D0
		.rg_nothi\@:
		MOVEQ	#$3F,D3
		AND.B	4*\1+1(A3),D3		;instrument number | OPTM
		BNE.S	.rg_inst\@
		MOVE.B	D0,t03d+\1*T03SZ+trk_currnote-DB(A6)	;no instrument: note only | OPTM
		BEQ.S	.rg_end\@
		MOVE.B	D0,t03d+\1*T03SZ+trk_prevnote-DB(A6)
		BRA.S	.rg_end\@
		.rg_inst\@:
		MOVE.L	D0,t03d+\1*T03SZ+trk_soffset-DB(A6)	;soffset=0 miscflags=0 currnote | OPTM
		BEQ.S	.rg_nonote\@
		MOVE.B	D0,t03d+\1*T03SZ+trk_prevnote-DB(A6)	;prevnote | OPTM
		.rg_nonote\@:
	IFNE INSTR_TRACKING
		MOVE.B	D3,MED_TRK_0_INST+2*\1-DB(A6)	;TRACK INSTR# | OPTM
		MOVE.B	D0,MED_TRK_0_INST+2*\1+1-DB(A6)	;TRACK NOTE | OPTM
	ENDC
		SUBQ.B	#1,D3
		MOVE.B	D3,t03d+\1*T03SZ+trk_previnstr-DB(A6)	;remember instr. number! | OPTM
		ASL.W	#3,D3
		LEA	0(A4,D3.W),A0		;A0 contains now ADDress of it | OPTM
		MOVE.L	A0,t03d+\1*T03SZ+trk_previnstra-DB(A6)	; | OPTM
		MOVE.B	inst_svol(A0),t03d+\1*T03SZ+trk_prevvol-DB(A6)	;vol of this instr | OPTM
		MOVE.L	0(A1,D3.W),t03d+\1*T03SZ+trk_inithold-DB(A6)	;hold, decay, -, finetune | OPTM
	IFEQ OPT_STRANS
		MOVE.B	inst_strans(A0),t03d+\1*T03SZ+trk_stransp-DB(A6)	;(over the -) | OPTM
	ENDC
		MOVE.B	4(A1,D3.W),t03d+\1*T03SZ+trk_outputdev-DB(A6)	;output dev | OPTM
		.rg_end\@:
		ENDM
	ENDC

	IFNE OPT_PFXM
; -------- OPTM_PREFX_MASK: one track of the pre-fx loop, \1 = track #, \2 =
; offset of its command from A3, \3 = 1: called from _IntHandler (0F through
; OPT_PFX2). D3 = PFXMASK. Same work as OPT_PREFXF, but commands without
; work in DoPreFX are not dispatched, 0C ($00-$7F) and 09 are done here
; (OPTM_PFX_HOLD: and 08). | OPTM
OPT_PFXF:	MACRO
		CLR.B	t03d+\1*T03SZ+trk_fxtype-DB(A6)	;| OPTM
		MOVE.B	\2(A3),D0			;commAND # | OPTM
		BEQ.S	.pm_end\@
		CMP.B	#$0C,D0
		BNE.S	.pm_n0c\@
		MOVEQ	#0,D4
		MOVE.B	\2+1(A3),D4		;data byte | OPTM
		BMI.S	.pm_call\@		;$80-$FF: set default volume, DoPreFX | OPTM
		BTST	#4,msng_flags(A4)		;as DoPreFX .f_0c: hex? | OPTM
		BNE.S	.pm_hex\@
		LEA	dectab(PC),A0
		MOVE.B	0(A0,D4.W),D4		;decimal: tens * 10 + units | OPTM
		.pm_hex\@:
	IFNE CHECK
		CMP.B	#64,D4
		BHI.S	.pm_end\@			;as .volhex | OPTM
	ENDC
		MOVE.B	D4,t03d+\1*T03SZ+trk_prevvol-DB(A6)	;as .plr_setvol | OPTM
		BRA.S	.pm_end\@
		.pm_n0c\@:
		BTST	D0,D3			;bit (cmd & $1F) of PFXMASK | OPTM
		BEQ.S	.pm_end\@			;nothing to do before the notes | OPTM
		MOVEQ	#0,D4
		MOVE.B	\2+1(A3),D4		;data byte | OPTM
		CMP.B	#$09,D0
	IFEQ OPT_PFX8
		BNE.S	.pm_call\@
	ELSE
		BNE.S	.pm_n09\@		;not 09 (17c: 08 below) | OPTM
	ENDC
	IFNE CHECK
		AND.B	#$1F,D4			;as DoPreFX .f_09 | OPTM
		BNE.S	.pm_t2\@
		MOVEQ	#$20,D4
		.pm_t2\@:
	ENDC
		MOVE.B	D4,msng_tempo2(A4)		;as DoPreFX .f_09: ticks per line | OPTM
		BRA.S	.pm_end\@
	IFNE OPT_PFX8
	; -------- OPTM_PFX_HOLD: 08 as DoPreFX .f_08 (flags of the 09 compare) | OPTM
		.pm_n09\@:
		BHI.S	.pm_call\@		;0B-1F: DoPreFX | OPTM
		CMP.B	#$08,D0	; | OPTM
		BNE.S	.pm_call\@		;03: DoPreFX | OPTM
		MOVEQ	#$0F,D0	; | OPTM
		AND.B	D4,D0			;right = hold | OPTM
		MOVE.B	D0,t03d+\1*T03SZ+trk_inithold-DB(A6)	;as DoPreFX .f_08 | OPTM
		LSR.B	#4,D4			;left = decay | OPTM
		MOVE.B	D4,t03d+\1*T03SZ+trk_initdecay-DB(A6)	; | OPTM
		BRA.S	.pm_end\@	; | OPTM
	ENDC
		.pm_call\@:
		AND.W	#$1F,D0
		LEA	t03d+\1*T03SZ-DB(A6),A5	;this track's struct | OPTM
		MOVEQ	#\1,D7			;track # for DoPreFX | OPTM
	IFNE \3
		CMP.B	#$0F,D0
		BNE.S	.pm_bsr\@
		BSR.W	OPT_PFX2			;FFE needs 2 return addresses | OPTM
		BRA.S	.pm_end\@
		.pm_bsr\@:
	ENDC
		BSR.W	DoPreFX			;(sets trk_fxtype if no play) | OPTM
		.pm_end\@:
		ENDM
	ENDC

; _IntHandler play notes (was .plr_loop2) | OPTM
OPT_PLAYTRK:	MACRO
		LEA	t03d+\1*T03SZ-DB(A6),A5	;this track's struct | OPTM
		TST.B	trk_fxtype(A5)
		BNE.S	.plr_loop2_end\@
		MOVE.B	trk_currnote(A5),D1
		BEQ.S	.plr_loop2_end\@
		MOVEQ	#\1,D7			;track # for _PlayNote | OPTM
		EXT.W	D1
		MOVEQ	#0,D3
		MOVE.B	trk_previnstr(A5),D3		;instr #
		MOVEA.L	trk_previnstra(A5),A3		;instr data ADDress
		MOVE.B	trk_inithold(A5),trk_noteoffcnt(A5)	;initialize hold
		BNE.S	.plr_nohold0\@			;not 0 -> OK
		ST	trk_noteoffcnt(A5)			;0 -> hold = 0xff (-1)
		.plr_nohold0\@:
		BSR	_PlayNote				;play it
		.plr_loop2_end\@:
		ENDM
	IFNE OPT_NB_ON
; -------- OPTM_NOTE_BATCH: the 4 OPT_PLAYTRK of a row in 3 passes ---------
; 1) OPT_NB1: which notes take the sample table path of _PlayNote
;    (.pnt_smp)? The same tests as OPT_PLAYTRK + _PlayNote: note, trk_fxtype
;    0, output device 0, no sample offset, table guard = trk_previnstra.
;    For the other notes: the same tests as _PlayNote up to its DMA stop
;    (table hybrid: yes, table synth: not after a synth, normal code:
;    NoteStopPred or, SYNTH=0 CHECK=0, an instrument is set).
;    Nothing is written. All these channels are stopped with ONE DMACON
;    write, time stamp and longest old period (= what the stops in
;    _PlayNote do, they skip it: DMAprestop).
; 2) OPT_NB2: the table notes, = .pnt_smp + OPT_NOTEPER inlined, fixed
;    addresses.
; 3) OPT_NB3: the other tracks: OPT_PLAYTRK as before.
; Each channel still gets its DMA off before its ptr/len writes: per channel
; the register stream is the same, only the order between channels changes.
; Pass 1, \1 = track #, \2 = data register for its table offset. In: D1 = 0,
; D6 = 0, D7 = 0. Out: table note: bit \1 of D6 set, D\2 = instr # * 16
; (its old period: pass 2, after the stop). Other note: bit 16+\1 of D6
; set (pass 3), and if _PlayNote stops the channel bit \1 of D1 and D7 =
; longest old period (as OPT_OFFPER). Trashes D0, A0, A5. OPTM_NB_HYBRID:
; a table hybrid sets bit 20+\1 instead of 16+\1 (D\2 as a table note). | OPTM
OPT_NB1:	MACRO
		MOVE.B	t03d+\1*T03SZ+trk_currnote-DB(A6),D0	;note? | OPTM
		BEQ.S	.nb1_x\@	; | OPTM
		MOVE.W	t03d+\1*T03SZ+trk_outputdev-DB(A6),D0	;+ trk_fxtype | OPTM
		OR.W	t03d+\1*T03SZ+trk_soffset-DB(A6),D0	;sample offset? | OPTM
		BNE.S	.nb1_ns\@			;no play/MIDI/offset | OPTM
		MOVEQ	#0,D\2	; | OPTM
		MOVE.B	t03d+\1*T03SZ+trk_previnstr-DB(A6),D\2	;instr # | OPTM
		LSL.W	#4,D\2			;16 bytes per entry | OPTM
		MOVE.L	notetab-DB(A6,D\2.W),D0	;guard | OPTM
		SUB.L	t03d+\1*T03SZ+trk_previnstra-DB(A6),D0	; | OPTM
		BNE.S	.nb1_tab\@		;not a table sample | OPTM
		ADDQ.B	#1<<\1,D6			;(bit \1 still 0: = BSET) | OPTM
		BRA.S	.nb1_x\@			;old period: pass 2 | OPTM
	IFNE OPT_NBHY
		.nb1_hyb\@:
		BSET	#20+\1,D6			;hybrid: pass 3, OPT_NBHY | OPTM
		BRA.S	.nb1_stp\@			;always stopped (old period) | OPTM
	ENDC
		.nb1_tab\@:
	IFEQ OPT_NBHY
		BSET	#16+\1,D6			;played in pass 3 | OPTM
	ENDC
	IFNE SYNTH
		SUBQ.L	#1,D0	; | OPTM
	IFEQ OPT_NBHY
		BEQ.S	.nb1_stp\@		;hybrid: always stopped | OPTM
	ELSE
		BEQ.S	.nb1_hyb\@		;hybrid: always stopped, OPT_NBHY plays it | OPTM
		BSET	#16+\1,D6			;played in pass 3 (BSET keeps V) | OPTM
	ENDC
		BVC.S	.nb1_slow\@		;not a synth: normal code | OPTM
		TST.B	t03d+\1*T03SZ+trk_synthtype-DB(A6)	; | OPTM
		BGT.S	.nb1_x\@			;synth after synth: keeps running | OPTM
		BRA.S	.nb1_stp\@	; | OPTM
	ELSE
		BRA.S	.nb1_slow\@	; | OPTM
	ENDC
		.nb1_ns\@:
		TST.B	t03d+\1*T03SZ+trk_fxtype-DB(A6)	; | OPTM
		BNE.S	.nb1_x\@			;not played | OPTM
		BSET	#16+\1,D6			;played in pass 3 | OPTM
		.nb1_slow\@:			;normal code of _PlayNote | OPTM
	IFEQ SYNTH|CHECK
		TST.L	t03d+\1*T03SZ+trk_previnstra-DB(A6)	;_PlayNote stops it if set | OPTM
	ELSE
		LEA	t03d+\1*T03SZ-DB(A6),A5	; | OPTM
		BSR.W	NoteStopPred		;does _PlayNote stop it? | OPTM
	ENDC
		BEQ.S	.nb1_x\@			;no: nothing to do | OPTM
		.nb1_stp\@:
		ADDQ.B	#1<<\1,D1			;stopped in the batch | OPTM
	IFNE OPTM_DMA_WAIT
		MOVE.W	t03d+\1*T03SZ+trk_prevper-DB(A6),D0	;old period | OPTM
	IFNE SYNTH
		TST.L	t03d+\1*T03SZ+trk_synthptr-DB(A6)	; | OPTM
		BEQ.S	.nb1_cmp\@	; | OPTM
		CMP.W	t03d+\1*T03SZ+trk_newper-DB(A6),D0	;synth: the period last pushed | OPTM
		BCC.S	.nb1_cmp\@	; | OPTM
		MOVE.W	t03d+\1*T03SZ+trk_newper-DB(A6),D0	; | OPTM
		.nb1_cmp\@:
	ENDC
		CMP.W	D0,D7	; | OPTM
		BCC.S	.nb1_x\@	; | OPTM
		MOVE.W	D0,D7			;longest so far | OPTM
	ENDC
		.nb1_x\@:
		ENDM
; Pass 2, \1 = track #, \2 = its table offset register (pass 1). In: D6 =
; batch mask, D7 = longest old period, A1 = _periodtable+32, A3 = notewrap.
; Same writes as OPT_PLAYTRK + .pnt_smp without the stop, D7 updated with
; the old period (the channel was stopped, as always by .pnt_smp). The instr.
; transpose is trk_stransp: written with trk_previnstra (= inst_strans of
; it) whenever an instrument is read. Trashes D0, D1, A0, A5. | OPTM
OPT_NB2:	MACRO
		BTST	#\1,D6	; | OPTM
		BEQ.W	.nb2_x\@			;not in the batch | OPTM
	IFNE OPTM_DMA_WAIT
		MOVE.W	t03d+\1*T03SZ+trk_prevper-DB(A6),D0	;old period (stopped) | OPTM
	IFNE SYNTH
		TST.L	t03d+\1*T03SZ+trk_synthptr-DB(A6)	; | OPTM
		BEQ.S	.nb2_cmp\@	; | OPTM
	IFNE OPT_NBSP
		CLR.L	t03d+\1*T03SZ+trk_synthptr-DB(A6)	;(17e: not below, 0 already) | OPTM
	ENDC
		CMP.W	t03d+\1*T03SZ+trk_newper-DB(A6),D0	;synth: the period last pushed | OPTM
		BCC.S	.nb2_cmp\@	; | OPTM
		MOVE.W	t03d+\1*T03SZ+trk_newper-DB(A6),D0	; | OPTM
		.nb2_cmp\@:
	ENDC
		CMP.W	D0,D7	; | OPTM
		BCC.S	.nb2_per\@	; | OPTM
		MOVE.W	D0,D7			;longest so far | OPTM
	IFNE OPTM_DMA_FASTEND
	; D7 <= 449 here (pass 1 fixup), so a period above 448 always gets here
		CMP.W	#448,D0
		BLS.S	.nb2_per\@	; | OPTM
		MOVE.W	#124,$dff0a6+\1*16	;low note: 2nd byte of its last word at 124 | OPTM
		MOVE.W	#449,D7			;exact wait in _DMAWaitOff | OPTM
		MOVE.L	$dff004,DMAfepos-DB(A6)	;beam after the write | OPTM
		CMP.W	DMAoffbig-DB(A6),D0
		BLS.S	.nb2_per\@	; | OPTM
		MOVE.W	D0,DMAoffbig-DB(A6)		;longest fast-ended period | OPTM
	ENDC
		.nb2_per\@:
	ENDC
		MOVE.B	t03d+\1*T03SZ+trk_inithold-DB(A6),D0	;initialize hold | OPTM
		BNE.S	.nb2_hold\@		;not 0 -> OK | OPTM
		MOVEQ	#-1,D0			;0 -> hold = 0xff (-1) | OPTM
		.nb2_hold\@:
		MOVE.B	D0,t03d+\1*T03SZ+trk_noteoffcnt-DB(A6)	; | OPTM
		MOVEQ	#0,D1	; | OPTM
		MOVE.B	t03d+\1*T03SZ+trk_currnote-DB(A6),D1	;note | OPTM
		ADD.B	msng_playtransp(A4),D1	;ADD play tranSPose | OPTM
		ADD.B	t03d+\1*T03SZ+trk_stransp-DB(A6),D1	;AND instr. tranSPose | OPTM
	IFNE OPT_NB_WRAP
		MOVE.B	0(A3,D1.W),D1		;-1, range, *2 (notewrap) | OPTM
	ELSE
		SUBQ.B	#1,D1	; | OPTM
		.nb2_tlw\@:
		TST.B	D1	; | OPTM
		BPL.S	.nb2_nlow\@	; | OPTM
		ADD.B	#12,D1			;note was too low, octave up | OPTM
		BRA.S	.nb2_tlw\@	; | OPTM
		.nb2_nlow\@:
		CMP.B	#62,D1	; | OPTM
		BLE.S	.nb2_nhi\@	; | OPTM
		SUB.B	#12,D1			;note was too high, octave down | OPTM
		.nb2_nhi\@:
		ADD.B	D1,D1	; | OPTM
	ENDC
		MOVE.B	t03d+\1*T03SZ+trk_finetune-DB(A6),D0	;finetune value | OPTM
		ADD.B	D0,D0	; | OPTM
		ADD.B	D0,D0			;multiply by 4... | OPTM
		EXT.W	D0			;extend | OPTM
		MOVEA.L	0(A1,D0.W),A5		;period table ADDress | OPTM
		MOVE.L	A5,t03d+\1*T03SZ+trk_periodtbl-DB(A6)	; | OPTM
		MOVE.W	0(A5,D1.W),t03d+\1*T03SZ+trk_prevper-DB(A6)	;period | OPTM
		LEA	notetab+4-DB(A6,D\2.W),A0	;table entry + 4 | OPTM
		MOVE.L	(A0)+,$dff0a0+\1*16+ac_ptr	;ac_ptr | OPTM
		MOVE.W	(A0)+,$dff0a0+\1*16+ac_len	;ac_len | OPTM
		MOVE.L	(A0)+,t03d+\1*T03SZ+trk_sampleptr-DB(A6)	;loop ptr (or _chipzero) | OPTM
		MOVE.W	(A0),t03d+\1*T03SZ+trk_samplelen-DB(A6)	;loop len (or 1) | OPTM
		CLR.W	t03d+\1*T03SZ+trk_vibroffs-DB(A6)	;CLR viBRAto/tremolo offset | OPTM
	IFNE SYNTH
	IFEQ OPT_NBSP
		CLR.L	t03d+\1*T03SZ+trk_synthptr-DB(A6)	; | OPTM
	ENDC
		CLR.B	t03d+\1*T03SZ+trk_synthtype-DB(A6)	; | OPTM
	ENDC
	IFNE HOLD
		CLR.B	t03d+\1*T03SZ+trk_fadespd-DB(A6)	;no fade yet.. | OPTM
		MOVE.B	t03d+\1*T03SZ+trk_initdecay-DB(A6),t03d+\1*T03SZ+trk_decay-DB(A6) ;set decay | OPTM
	ENDC
		.nb2_x\@:
		ENDM
; Pass 3, \1 = track #: the other notes (D6 = their mask): OPT_PLAYTRK.
; Known from pass 1: trk_fxtype 0, a note. SYNTH=0: not a table note, so
; _PlayNote is entered after its table tests (.pnt_slow). | OPTM
OPT_NB3:	MACRO
		BTST	#\1,D6	; | OPTM
		BEQ.S	.nb3_x\@			;table note or no note | OPTM
	IFNE IFFMOCT
		MOVE.W	D6,-(SP)			;_PlayNote uses D6 (IFFMOCT) | OPTM
	ENDC
	IFNE SYNTH
		OPT_PLAYTRK	\1			;(maybe a hybrid/synth table note) | OPTM
	ELSE
		LEA	t03d+\1*T03SZ-DB(A6),A5	;this track's struct | OPTM
		MOVE.B	trk_currnote(A5),D1	; | OPTM
		MOVEQ	#\1,D7			;track # for _PlayNote | OPTM
		EXT.W	D1	; | OPTM
		MOVEQ	#0,D3	; | OPTM
		MOVE.B	trk_previnstr(A5),D3		;instr # | OPTM
		MOVEA.L	trk_previnstra(A5),A3		;instr data ADDress | OPTM
		MOVE.B	trk_inithold(A5),trk_noteoffcnt(A5)	;initialize hold | OPTM
		BNE.S	.nb3_hold\@			;not 0 -> OK | OPTM
		ST	trk_noteoffcnt(A5)			;0 -> hold = 0xff (-1) | OPTM
		.nb3_hold\@:
		BSR	OPT_PNSLOW			;play it (normal code) | OPTM
	ENDC
	IFNE IFFMOCT
		MOVE.W	(SP)+,D6	; | OPTM
	ENDC
		.nb3_x\@:
		ENDM
	IFNE OPT_NBHY
; -------- OPTM_NB_HYBRID: pass 3, a hybrid note of the table (bit 4+\1 of
; D6 after the SWAP), \1 = track #, \2 = its table offset register (pass 1:
; instr # * 16). The batch stopped it and pass 1 took its old period (as for
; the other pass 3 notes). Same writes as OPT_PLAYTRK + _PlayNote\.pnt_hyb
; after its stop (.pnt_hybnostp + OPT_NOTEPER + OPT_HSN2): fixed addresses,
; no BSR/RTS, no repeated tests. Instr. transpose = trk_stransp, as OPT_NB2.
; In: A1 = _periodtable+32, A3 = notewrap. Keeps D2-D7. Trashes D0, D1, A0,
; A5. | OPTM
OPT_NBHY:	MACRO
		BTST	#4+\1,D6	; | OPTM
		BEQ.W	.nbh_x\@			;not a hybrid note | OPTM
		MOVE.B	t03d+\1*T03SZ+trk_inithold-DB(A6),D0	;initialize hold | OPTM
		BNE.S	.nbh_hold\@		;not 0 -> OK | OPTM
		MOVEQ	#-1,D0			;0 -> hold = 0xff (-1) | OPTM
		.nbh_hold\@:
		MOVE.B	D0,t03d+\1*T03SZ+trk_noteoffcnt-DB(A6)	; | OPTM
		MOVEQ	#0,D1	; | OPTM
		MOVE.B	t03d+\1*T03SZ+trk_currnote-DB(A6),D1	;note | OPTM
		ADD.B	msng_playtransp(A4),D1	;ADD play tranSPose | OPTM
		ADD.B	t03d+\1*T03SZ+trk_stransp-DB(A6),D1	;AND instr. tranSPose | OPTM
		MOVE.B	D1,D0	; | OPTM
		SUBQ.B	#1,D0	; | OPTM
		MOVE.B	D0,t03d+\1*T03SZ+trk_prevnote2-DB(A6)	;note - 1 (before the range check) | OPTM
	IFNE OPT_NB_WRAP
		MOVE.B	0(A3,D1.W),D1		;-1, range, *2 (notewrap) | OPTM
	ELSE
		MOVE.B	D0,D1	; | OPTM
		.nbh_tlw\@:
		TST.B	D1	; | OPTM
		BPL.S	.nbh_nlow\@	; | OPTM
		ADD.B	#12,D1			;note was too low, octave up | OPTM
		BRA.S	.nbh_tlw\@	; | OPTM
		.nbh_nlow\@:
		CMP.B	#62,D1	; | OPTM
		BLE.S	.nbh_nhi\@	; | OPTM
		SUB.B	#12,D1			;note was too high, octave down | OPTM
		.nbh_nhi\@:
		ADD.B	D1,D1	; | OPTM
	ENDC
		MOVE.B	t03d+\1*T03SZ+trk_finetune-DB(A6),D0	;finetune value | OPTM
		ADD.B	D0,D0	; | OPTM
		ADD.B	D0,D0			;multiply by 4... | OPTM
		EXT.W	D0			;extend | OPTM
		MOVEA.L	0(A1,D0.W),A5		;period table ADDress | OPTM
		MOVE.L	A5,t03d+\1*T03SZ+trk_periodtbl-DB(A6)	; | OPTM
		MOVE.W	0(A5,D1.W),t03d+\1*T03SZ+trk_prevper-DB(A6)	;period | OPTM
		LEA	notetab+4-DB(A6,D\2.W),A0	;table entry + 4 | OPTM
		MOVE.L	(A0)+,$dff0a0+\1*16+ac_ptr	;ac_ptr (waveform 0) | OPTM
		MOVE.W	(A0)+,$dff0a0+\1*16+ac_len	;ac_len | OPTM
		MOVE.L	(A0)+,t03d+\1*T03SZ+trk_sampleptr-DB(A6)	;loop ptr | OPTM
		MOVE.W	(A0),t03d+\1*T03SZ+trk_samplelen-DB(A6)	;loop len | OPTM
		MOVEQ	#0,D0	; | OPTM
		MOVE.W	D0,t03d+\1*T03SZ+trk_vibroffs-DB(A6)	;CLR viBRAto/tremolo offset | OPTM
	IFNE HOLD
		MOVE.B	D0,t03d+\1*T03SZ+trk_fadespd-DB(A6)	;no fade yet.. | OPTM
		MOVE.B	t03d+\1*T03SZ+trk_initdecay-DB(A6),t03d+\1*T03SZ+trk_decay-DB(A6) ;set decay | OPTM
	ENDC
		OR.W	#1<<\1,DMAonmsk-DB(A6)	; | OPTM
		ST	t03d+\1*T03SZ+trk_synthtype-DB(A6)	;hybrid | OPTM
		MOVE.W	D\2,D1	; | OPTM
		LSR.W	#2,D1			;instr # * 4 | OPTM
		MOVEA.L	mmd_smplarr(A2),A0	; | OPTM
		MOVEA.L	0(A0,D1.W),A0		;synth instrument | OPTM
		MOVE.L	A0,t03d+\1*T03SZ+trk_synthptr-DB(A6)	; | OPTM
	; = OPT_HSN2 (handleSynthnote\.hSn2), D0 = 0 | OPTM
		LEA	t03d+\1*T03SZ+trk_arpgoffs-DB(A6),A5	; | OPTM
		MOVE.L	D0,(A5)+			;arpgoffs, arpsoffs | OPTM
		MOVE.L	D0,(A5)+			;volxcnt, wfxcnt, volcmd | OPTM
		BTST	#0,t03d+\1*T03SZ+trk_miscflags-DB(A6)	; | OPTM
		BEQ.S	.nbh_nocmdE\@	; | OPTM
		ADDQ.L	#2,A5			;cmd E given, don't cLEAr trk_wfcmd! | OPTM
		MOVE.W	D0,(A5)+			;volwait, wfwait | OPTM
		BRA.S	.nbh_wf\@	; | OPTM
		.nbh_nocmdE\@:
		MOVE.L	D0,(A5)+			;wfcmd, volwait, wfwait | OPTM
		.nbh_wf\@:
		MOVE.L	D0,(A5)+			;synthvibspd, wfchgspd | OPTM
		MOVE.L	D0,(A5)+			;perchg, envptr | OPTM
		MOVE.L	D0,(A5)+			;envptr, synvibdep | OPTM
		MOVE.L	#sinetable,(A5)+		;synvibwf | OPTM
		MOVE.W	D0,(A5)+			;synviboffs | OPTM
		MOVE.W	18(A0),(A5)+		;initvolxspd, initwfxspd | OPTM
		MOVE.B	D0,(A5)			;volchgspd | OPTM
		.nbh_x\@:
		ENDM
	ENDC
	ENDC
	ENDC

	IFNE OPTM_RASTER_INLINE*SHOW_RASTER_USAGE
; -------- OPTM_RASTER_INLINE: _RasterUsageEnd inlined, \1 = DB ----------
; Same code as _RasterUsageEnd (see there), DB-relative, no BSR/RTS.
; D0 = VPOSR:VHPOSR read at exit.
OPT_RASTEREND:	MACRO
	IFNE OPTM_INT_EXIT
	; OPTM_INT_EXIT: the raw difference is exact when the bits above V8 (LOF,
	; LOL, chip id) did not change; then 0 <= D0 < 1 frame means no frame end
	; was crossed and the masked code below would give the same D0. Else
	; (crossed, or LOF/LOL changed) the original code runs. | OPTM
		SUB.L	MED_RASTER_T0-DB(\1),D0	;exit - entry | OPTM
		CMP.L	#RASTER_FRAME_LINES<<8,D0
		BLO.S	.ru_nowrap\@		;usual case: done | OPTM
		ADD.L	MED_RASTER_T0-DB(\1),D0	;exit value again | OPTM
	ENDC
		MOVE.L	MED_RASTER_T0-DB(\1),D1
		AND.L	#$1FFFF,D0
		AND.L	#$1FFFF,D1
		SUB.L	D1,D0
		BPL.S	.ru_nowrap\@
	IFNE OPTM_RASTER_TEAR
	; -------- OPTM_RASTER_TEAR: exit < entry is a frame end, or a torn read:
	; MOVE.L reads VPOSR 4 cycles before VHPOSR, so an entry read at line
	; 312->0 gives line 256, an exit read at 255->256 gives line 0, both at
	; hpos < 16. The difference is then 256 lines short (+313 would add 57).
	; A true frame end with such values needs a call of 57+ lines. Only on
	; this rare path (~1 call in 55), D1 = entry. | OPTM
		SUB.L	#$10000,D1		;entry - line 256 | OPTM
		BCS.S	.ru_vlo\@		;entry in lines 0-255 | OPTM
		CMP.L	#16,D1
		BCC.S	.ru_vfr\@		;usual frame end | OPTM
		.ru_vtorn\@:
		ADD.L	#$10000,D0		;torn read: +256 lines, no frame end | OPTM
		BRA.S	.ru_nowrap\@
		.ru_vlo\@:
		ADD.L	#$10000,D1		;entry again | OPTM
		ADD.L	D0,D1			;exit | OPTM
		CMP.L	#16,D1
		BCS.S	.ru_vtorn\@		;exit read line 0, hpos < 16: torn | OPTM
		.ru_vfr\@:
	ENDC
		ADD.L	#RASTER_FRAME_LINES<<8,D0	;crossed end of frame | OPTM
		.ru_nowrap\@:
	IFNE CIAB
		MOVE.B	$BFE801,D1		;TOD low byte: +1 every frame | OPTM
		CMP.B	MED_RASTER_TOD-DB(\1),D1
		BNE.S	.ru_newframe\@
		ADD.W	D0,MED_RASTER_SUM-DB(\1)	;same frame: just add | OPTM
		BCC.S	.ru_done\@
		MOVE.W	#$FFFF,MED_RASTER_SUM-DB(\1)
		BRA.S	.ru_done\@
		.ru_newframe\@:
		MOVE.B	D1,MED_RASTER_TOD-DB(\1)
		MOVE.W	MED_RASTER_SUM-DB(\1),D1	;total of the frame just ended | OPTM
		MOVE.W	D0,MED_RASTER_SUM-DB(\1)	;first call of the new one | OPTM
		MOVE.W	D1,D0
	ENDC
		MOVE.W	D0,MED_RASTER_LAST-DB(\1)
		CMP.W	MED_RASTER_PEAK-DB(\1),D0
		BLS.S	.ru_nopeak\@
		MOVE.W	D0,MED_RASTER_PEAK-DB(\1)
		.ru_nopeak\@:
		SUB.W	MED_RASTER_AVG-DB(\1),D0	;avg += (last-avg)/16 | OPTM
		ASR.W	#4,D0
		ADD.W	D0,MED_RASTER_AVG-DB(\1)
		.ru_done\@:
		ENDM
	ENDC

	IFNE OPT_QXNEAR
; -------- OPTM_INT_EXIT: quick exits of _IntHandler (nothing saved yet), put
; here so that its early checks reach them with short branches. | OPTM
_IntHandler_qx:
	IFNE RASTER_A6
		MOVE.L	$DFF004,D0		;VPOSR+VHPOSR at exit (first) | OPTM
		MOVEA.L	A1,A6			;(A6 is scratch for exec servers) | OPTM
		BRA.W	_IntHandler\.plr_qexitback
	ELSE
	IFNE VBLANK
		MOVEQ	#0,D0
	ENDC
		RTS				;as .plr_quickexit | OPTM
	ENDC
	ENDC

_IntHandler:	;MOVE.W	#$0F0,$DFF180		; show rastertime left down to $12c
	IFNE SHOW_RASTER_USAGE
	IFNE OPTM_RASTER_INLINE*(CIAB|VBLANK)
		MOVE.L	$DFF004,MED_RASTER_T0-DB(A1)	; VPOSR+VHPOSR at entry, A1 = DB | OPTM
	ELSE
		MOVE.L	$DFF004,MED_RASTER_T0	; VPOSR+VHPOSR at entry | KONEY
	ENDC
	ENDC
	; -------- OPTM: DB in A1 before saving regs (D0/D1/A0/A1 are scratch)
	IFEQ CIAB|VBLANK			;(else A1 = is_Data = DB already)
	IFNE OPTM_INT_ENTRY
		LEA	DB,A1			;early checks need DB | OPTM
	ENDC
	IFEQ OPTM_INT_ENTRY
	IFEQ OPTM_DMA_WAIT-2
		LEA	DB,A1			;loop vals push needs DB | OPTM
	ENDC
	ENDC
	ENDC
	IFEQ OPTM_DMA_WAIT-2
		MOVE.W	DMApending-DB(A1),D0	;channels started last tick | OPTM
		BEQ.S	.IH_nopush
		CLR.W	DMApending-DB(A1)
		BSR	_PushLoopVals		;write their loop ptr/len | OPTM
		.IH_nopush:
	ENDC
	IFNE OPTM_INT_ENTRY
	; -------- OPTM: early-exit checks before saving registers
		TST.B	bpmcounter-DB(A1)
		BMI.S	.IH_nobpm
		SUBQ.B	#1,bpmcounter-DB(A1)
	IFNE OPT_QXNEAR
		BGT.S	_IntHandler_qx		;not yet | OPTM
	ELSE
	IFNE RASTER_A6
		BGT.W	.plr_qexitA6		;not yet | OPTM
	ELSE
		BGT.W	.plr_quickexit		;not yet | OPTM
	ENDC
	ENDC
		MOVE.B	#4,bpmcounter-DB(A1)
		.IH_nobpm:
		MOVE.L	_module-DB(A1),D0
	IFNE OPT_QXNEAR
		BEQ.S	_IntHandler_qx		;no module | OPTM
	ELSE
	IFNE RASTER_A6
		BEQ.W	.plr_qexitA6		;no module | OPTM
	ELSE
		BEQ.W	.plr_quickexit		;no module | OPTM
	ENDC
	ENDC
		MOVEA.L	D0,A0
		TST.W	mmd_pstate(A0)
	IFNE OPT_QXNEAR
		BEQ.S	_IntHandler_qx		;stopped | OPTM
	ELSE
	IFNE RASTER_A6
		BEQ.W	.plr_qexitA6		;stopped | OPTM
	ELSE
		BEQ.W	.plr_quickexit		;stopped | OPTM
	ENDC
	ENDC
	IFNE CIAB|VBLANK
		MOVEM.L	D2-D7/A2-A4,-(SP)		;exec: A5/A6 are scratch | OPTM
	ENDC
	IFEQ CIAB|VBLANK
		MOVEM.L	D2-D7/A2-A6,-(SP)		;direct call: save all | OPTM
	ENDC
		MOVEA.L	A1,A6			;data base ADDress | OPTM
		MOVEA.L	A0,A2			;module | OPTM
	ENDC
	IFEQ OPTM_INT_ENTRY
		MOVEM.L	D2-D7/A2-A6,-(SP)
	IFNE CIAB|VBLANK
		MOVEA.L	A1,A6			;get data base ADDress (int_Data)
	ENDC
	IFEQ CIAB|VBLANK
		LEA	DB,A6			;don't expect A1 to contain DB ADDress
	ENDC
		TST.B	bpmcounter-DB(A6)
		BMI.S	.plr_nobpm
		SUBQ.B	#1,bpmcounter-DB(A6)
		BLE.S	.plr_bpmcnt0
		BRA.W	.plr_exit
		.plr_bpmcnt0:
		MOVE.B	#4,bpmcounter-DB(A6)
		.plr_nobpm:
		MOVEA.L	_module-DB(A6),A2
		MOVE.L	A2,D0
		BEQ.W	.plr_exit
		TST.W	mmd_pstate(A2)
		BEQ.W	.plr_exit
	ENDC
	IFNE OPTM_INT_EXIT
		MOVEQ	#0,D3			;(also the counter below) | OPTM
	IFEQ OPTM_DMA_IRQ
		MOVE.W	D3,DMAonmsk-DB(A6)	;clear from a register: faster | OPTM
	ELSE
		MOVE.L	D3,DMAonmsk-DB(A6)	;+ DMAoffmsk: stops of this tick | OPTM
	ENDC
		MOVEA.L	mmd_songinfo(A2),A4
	ELSE
	IFEQ OPTM_DMA_IRQ
		CLR.W	DMAonmsk-DB(A6)
	ELSE
		CLR.L	DMAonmsk-DB(A6)		;+ DMAoffmsk: stops of this tick | OPTM
	ENDC
		MOVEA.L	mmd_songinfo(A2),A4
		MOVEQ	#0,D3
	ENDC
	IFNE OPTM_DMA_WAIT*OPTM_DMA_FASTEND
	; -------- OPTM_DMA_FASTEND: no stop record from an earlier tick. A tick
	; with stops but no DMA on (e.g. a MIDI note on track 0-3) kept DMAoffper
	; and DMAoffbig, and the next tick with a stop waited for them from its
	; own stop (449 + an old DMAfepos: up to ~37 lines). A stopped channel
	; started again is stopped again by its note, which records its own
	; period. D3 = 0. | OPTM
		MOVE.L	D3,DMAoffper-DB(A6)	;+ DMAoffbig | OPTM
	ENDC
		MOVE.B	mmd_counter(A2),D3
		ADDQ.B	#1,D3
		CMP.B	msng_tempo2(A4),D3
		BGE.S	.plr_pnewnote		;play new note
		MOVE.B	D3,mmd_counter(A2)
	IFNE OPT_PREP
		BNE.W	.plr_fxprep		;do just fx (+ prepare a row?) | OPTM
	ELSE
	IFEQ FASTDOFX
		BNE.W	.nonewnote		;do just fx
	ELSE
		BNE.W	.nonewnote_fx		;do just fx (D3 = counter) | OPTM
	ENDC
	ENDC
	; --- new note!!
		.plr_pnewnote:
		CLR.B	mmd_counter(A2)
		TST.W	blkdelay-DB(A6)
		BEQ.S	.plr_noblkdelay
		SUBQ.W	#1,blkdelay-DB(A6)
		BNE.W	.nonewnote
	; --- now start to play it
	; -------- GET ADDRESS OF NOTE DATA --------------------------------------
		.plr_noblkdelay:
	IFNE OPTM_ROW_CURSOR
	; -------- OPTM: row prepared by AdvSngPtr on the previous row tick?
		MOVE.L	mmd_pblock(A2),D0		;block:line of this row | OPTM
		CMP.L	rc_key-DB(A6),D0
		BNE.S	.plr_rcnot1		;not the next line of the same block | OPTM
		MOVEA.L	rowptr-DB(A6),A3		;row address, dims already stored | OPTM
	IFNE OPT_ROWF
		CMP.W	#4,playtracks-DB(A6)	;(rc_key: MMD1/2 only) | OPTM
		BEQ.W	.plr_rf4			;4 tracks: fast path | OPTM
	IFNE OPT_RF3
		BCS.W	.plr_rf3			;1-3 tracks: fast path | OPTM
	ENDC
		BRA.S	.plr_rfold
	ELSE
		BRA.S	.plr_rcdone
	ENDC
		.plr_rcnot1:
		CMP.L	rc_key2-DB(A6),D0
		BNE.S	.plr_rcmiss		;not prepared: compute it | OPTM
		MOVEQ	#-1,D0			;key used once: rowptr moves on, a | OPTM
		MOVE.L	D0,rc_key2-DB(A6)		;later write of this pline must miss | OPTM
		MOVEA.L	rc_blk-DB(A6),A0
		CMPA.L	dims_blk-DB(A6),A0
		BEQ.S	.plr_rcdims		;dims already stored | OPTM
		BSR.W	StoreBlockDims		;new block: store its dims | OPTM
		.plr_rcdims:
		MOVEA.L	rowptr-DB(A6),A3		;row address | OPTM
		BRA.S	.plr_rcdone
		.plr_rcmiss:
		MOVEQ	#-1,D0			;rowptr is rewritten below: drop a | OPTM
		MOVE.L	D0,rc_key2-DB(A6)		;pending new-block row (ext. pline write) | OPTM
	IFNE OPT_PREP
		SF	rc_prep-DB(A6)		;(and a RowPrep not run yet) | OPTM
	ENDC
	ENDC
		MOVE.W	mmd_pblock(A2),D0
		BSR.W	GetNoteDataAddr
	IFNE OPTM_CACHE_ROW_PTRS|OPTM_ROW_CURSOR
		MOVE.L	A3,rowptr-DB(A6)		;row address for DoPreFXLoop | OPTM
	ENDC
	IFNE OPTM_ROW_CURSOR|OPTM_CACHE_ROW_PTRS
		MOVE.W	mmd_pline(A2),D0
		CMP.W	numlines-DB(A6),D0
		BHI.W	.plr_rcclamp		;line beyond the block (A3 clamped) | OPTM
		.plr_rcdone:
	ENDC
	IFNE OPT_ROWF
	IFNE PLAYMMD0
		CMP.B	#'1',3(A2)
		BLT.S	.plr_rfold		;MMD0: code below | OPTM
	ENDC
		CMP.W	#4,playtracks-DB(A6)
		BEQ.W	.plr_rf4			;4 tracks: fast path | OPTM
	IFNE OPT_RF3
		BCS.W	.plr_rf3			;1-3 tracks: fast path | OPTM
	ENDC
		.plr_rfold:			;(and rows past the block end) | OPTM
	ENDC
		MOVEQ	#0,D4
	IFNE PLAYMMD0
		CMP.B	#'1',3(A2)
		SGE	D5			;D5 set -> >= MMD1
	ENDC
	IFNE OPTM_UNROLL_TRACKS
	; -------- OPTM: TRACK LOOP UNROLLED, 4 TRACKS ---------------------------
		CMP.W	#4,playtracks-DB(A6)	;unrolled code is for 4 tracks only | OPTM
		BNE.W	.plr_rdloop
		OPT_RDTRK	0
		OPT_RDTRK	1
		OPT_RDTRK	2
		OPT_RDTRK	3
	IFNE OPT_PREFX_ON
	IFNE FASTDOFX
	IFNE OPT_FXROWOK
		MOVE.B	#1,dofx_dirty-DB(A6)	;row of 4 tracks: DoFX fast path holds | OPTM
	ELSE
		ST	dofx_dirty-DB(A6)		;row: recheck DoFX fast path | OPTM
	ENDC
	ENDC
		BSR.W	DoPreFXLoop\.pf_4		;4 tracks: skip its check | OPTM
		BRA.W	.plr_play4		;and the play loop's one | OPTM
	ELSE
		BRA.W	.plr_rddone
	ENDC
	IFNE OPT_ROWF
	; -------- OPTM_ROW_FAST: 4 tracks, MMD1/2, A3 = row = rowptr ------------
	; Notes as OPT_RDTRK, then page 0 pre-fx as DoPreFXLoop\.pf_4, inline.
		.plr_rf4:
		LEA	irec-DB(A6),A1		;instrument records | OPTM
		OPT_RDTRKF	0
		OPT_RDTRKF	1
		OPT_RDTRKF	2
		OPT_RDTRKF	3
	IFNE FASTDOFX
	IFNE OPT_RFOK
		MOVE.B	#1,dofx_dirty-DB(A6)	;4 tracks, cache filled below: DoFX fast path holds (14b) | OPTM
	ELSE
		ST	dofx_dirty-DB(A6)		;row: recheck DoFX fast path | OPTM
	ENDC
	ENDC
	IFEQ OPT_PFXM
		BSR.W	DoPreFXLoop\.pf_4		;pre-fx as before | OPTM
	ELSE
		MOVE.L	mmd_pblock(A2),fxcache_key-DB(A6) ;fill DoFX cache | OPTM
		ADDQ.L	#2,A3			;MMD1/2: cmd = note+2 | OPTM
		MOVE.L	A3,fxcache_ptr-DB(A6)
	IFNE PLAYMMD0
		MOVE.W	#4,fxcache_adv-DB(A6)	;(PLAYMMD0=0: it is always 4) | OPTM
	ENDC
		CLR.W	fxcache_top-DB(A6)		;only page 0 valid so far | OPTM
		MOVE.L	#PFXMASK,D3		;commands with work in DoPreFX | OPTM
		OPT_PFXF	0,0,1
		OPT_PFXF	1,4,1
		OPT_PFXF	2,8,1
		OPT_PFXF	3,12,1
	IFEQ OPT_RFP1
		TST.W	numpages-DB(A6)
		BEQ.W	.plr_play4
		BSR.W	DoPreFXLoop\.pf_pages2	;extra pages (D3 = PFXMASK) | OPTM
	ELSE
		MOVE.W	numpages-DB(A6),D5		;extra command pages? | OPTM
		BEQ.W	.plr_play4			; | OPTM
	; -------- OPTM_ROW_PAGE1: page 1 as DoPreFXLoop\.pf_pageloop does it:
	; row offset (rowptr - block - 8) / 2, DoFX cache entry 1 (FXCACHE_PAGES
	; is 4), then its 4 commands. A3 = rowptr + 2. | OPTM
		MOVEQ	#-10,D2	; | OPTM
		ADD.L	A3,D2	; | OPTM
		SUB.L	dims_blk-DB(A6),D2		;line * numtracks * 4 | OPTM
		LSR.L	#1,D2			;line * numtracks * 2 | OPTM
		MOVEA.L	pagetbl-DB(A6),A0	; | OPTM
		MOVEA.L	4(A0),A3			;command data of page 1 | OPTM
		ADDA.L	D2,A3	; | OPTM
		MOVE.L	A3,fxcache_ptr+4-DB(A6)	;cmd pointer of page 1 | OPTM
		MOVE.W	#1,fxcache_top-DB(A6)	; | OPTM
		OPT_PFXF	0,0,1	; | OPTM
		OPT_PFXF	1,2,1	; | OPTM
		OPT_PFXF	2,4,1	; | OPTM
		OPT_PFXF	3,6,1	; | OPTM
		SUBQ.W	#1,D5	; | OPTM
		BEQ.W	.plr_play4			;page 1 was the last | OPTM
		MOVEQ	#2,D5			;pages 2..: DoPreFXLoop (D3 = PFXMASK) | OPTM
		BSR.W	DoPreFXLoop\.pf_pageloop	; | OPTM
	ENDC
	ENDC
		BRA.W	.plr_play4
	ENDC
	IFNE OPT_RF3
	; -------- OPTM_ROW_FAST3: 1-3 tracks, MMD1/2, A3 = row = rowptr ----------
	; The work of the generic loops below (notes, DoPreFXLoop page 0 with its
	; DoFX cache fill, play) as 15a does it, a track count test after tracks
	; 0 and 1 (0 tracks: 1, as the loops). D6 = playtracks is kept by
	; OPT_RDTRKF and DoPreFX (DoPreFXLoop's loop keeps its D6 there too). | OPTM
		.plr_rf3:
		LEA	irec-DB(A6),A1		;instrument records | OPTM
		MOVE.W	playtracks-DB(A6),D6	; | OPTM
		OPT_RDTRKF	0	; | OPTM
		CMP.W	#2,D6	; | OPTM
		BCS.W	.rf3_rd			;1 track | OPTM
		OPT_RDTRKF	1	; | OPTM
		CMP.W	#3,D6	; | OPTM
		BCS.W	.rf3_rd			;2 tracks | OPTM
		OPT_RDTRKF	2	; | OPTM
		.rf3_rd:
	IFNE FASTDOFX
		ST	dofx_dirty-DB(A6)		;row: recheck DoFX fast path | OPTM
	ENDC
		MOVE.L	mmd_pblock(A2),fxcache_key-DB(A6) ;fill DoFX cache | OPTM
		ADDQ.L	#2,A3			;MMD1/2: cmd = note+2 | OPTM
		MOVE.L	A3,fxcache_ptr-DB(A6)	; | OPTM
	IFNE PLAYMMD0
		MOVE.W	#4,fxcache_adv-DB(A6)	;(PLAYMMD0=0: it is always 4) | OPTM
	ENDC
		CLR.W	fxcache_top-DB(A6)		;only page 0 valid so far | OPTM
		MOVE.L	#PFXMASK,D3		;commands with work in DoPreFX | OPTM
		OPT_PFXF	0,0,1	; | OPTM
		CMP.W	#2,D6	; | OPTM
		BCS.W	.rf3_pf	; | OPTM
		OPT_PFXF	1,4,1	; | OPTM
		CMP.W	#3,D6	; | OPTM
		BCS.W	.rf3_pf	; | OPTM
		OPT_PFXF	2,8,1	; | OPTM
		.rf3_pf:
		TST.W	numpages-DB(A6)		;extra command pages? | OPTM
		BEQ.W	.rf3_play	; | OPTM
		MOVEQ	#1,D5			;pages 1..: DoPreFXLoop's loop | OPTM
		BSR.W	DoPreFXLoop\.plr_loop1	; | OPTM
		.rf3_play:
		OPT_PLAYTRK	0	; | OPTM
		CMP.W	#2,playtracks-DB(A6)	; | OPTM
		BCS.W	.plr_playdone	; | OPTM
		OPT_PLAYTRK	1	; | OPTM
		CMP.W	#3,playtracks-DB(A6)	; | OPTM
		BCS.W	.plr_playdone	; | OPTM
		OPT_PLAYTRK	2	; | OPTM
		BRA.W	.plr_playdone	; | OPTM
	ENDC
		.plr_rdloop:
	ENDC
		MOVEQ	#0,D7			;number of track
		LEA	trackdataptrs-DB(A6),A1
	; -------- TRACK LOOP (FOR EACH TRACK) -----------------------------------
	IFNE INSTR_TRACKING				; ## KONEY MOD ##
	IFEQ OPTM_INSTR_TRACKING
		MOVEM.L	A2,-(SP)
	ENDC
	IFNE OPTM_INSTR_TRACKING
		MOVE.L	A2,-(SP)			;MOVEM of 1 reg is slower | OPTM
	ENDC
	IFEQ OPTM_DB_RELATIVE
		LEA	MED_TRK_0_INST,A2		; KONEY
	ENDC
	IFNE OPTM_DB_RELATIVE
		LEA	MED_TRK_0_INST-DB(A6),A2	;A6 = DB | OPTM
	ENDC
	ENDC					; ## KONEY MOD ##
		.plr_loop0:
		MOVEA.L	(A1)+,A5			; get ADDress of this track's struct
	; ---------------- get the note numbers
		MOVEQ	#0,D3
	IFNE PLAYMMD0
		TST.B	D5
		BNE.S	.plr_mmd1_1
		MOVE.B	(A3)+,D0
		MOVE.B	(A3),D3
		ADDQ.L	#2,A3
		LSR.B	#4,D3
		BCLR	#7,D0
		BEQ.S	.plr_bseti4
		BSET	#4,D3
		.plr_bseti4:
		BCLR	#6,D0
		BEQ.S	.plr_bseti5
		BSET	#5,D3
		.plr_bseti5:
		MOVE.B	D0,trk_currnote(A5)
		BEQ.S	.plr_nngok
		MOVE.B	D0,(A5)
		BRA.S	.plr_nngok
		.plr_mmd1_1:
	ENDC
		MOVE.B	(A3)+,D0			;get the number of this note
		BPL.S	.plr_nothinote
		MOVEQ	#0,D0
		.plr_nothinote:
		MOVE.B	D0,trk_currnote(A5)
		BEQ.S	.plr_nosetprevn
		MOVE.B	D0,(A5)
		.plr_nosetprevn:
		MOVE.B	(A3),D3			;instrument number
		ADDQ.L	#3,A3			;adv. to next track
	; ---------------- check if there's an instrument number
		.plr_nngok:
		AND.W	#$3F,D3
		BEQ.S	.noinstnum
	; ---------------- finally, save the number
	IFNE INSTR_TRACKING				; ## KONEY MOD ##
	IFEQ OPTM_INSTR_TRACKING
		MOVE.B	D3,(A2)+			; KONEY: TRACK INSTR#
		MOVE.B	D0,(A2)			; KONEY: TRACK INSTR#
		SUBQ	#1,A2			; KONEY: TRACK INSTR#
	ENDC
	IFNE OPTM_INSTR_TRACKING
		MOVE.B	D3,(A2)			;TRACK INSTR# | OPTM
		MOVE.B	D0,1(A2)			;TRACK NOTE | OPTM
	ENDC
	ENDC					; ## KONEY MOD ##
		SUBQ.B	#1,D3
		MOVE.B	D3,trk_previnstr(A5)	;remember instr. number!
	; ---------------- get the pointer of data's of this sample in Song-struct
		MOVE.W	D3,D0
		ASL.W	#3,D3
		LEA	0(A4,D3.W),A0		;A0 contains now ADDress of it
		MOVE.L	A0,trk_previnstra(A5)
	; ---------------- get volume
		MOVE.B	inst_svol(A0),trk_prevvol(A5)	;vol of this instr
		MOVE.B	inst_strans(A0),trk_stransp(A5)
	; ---------------- remember some values of this instrument
		LEA	holdvals-DB(A6),A0
		ADDA.W	D0,A0
	IFNE HOLD
		MOVE.B	(A0),trk_inithold(A5)	;hold
		MOVE.B	63(A0),trk_initdecay(A5)	;decay
	ENDC
		MOVE.B	2*63(A0),trk_finetune(A5)	;finetune
		MOVE.B	6*63(A0),trk_outputdev(A5)	;output dev
	; ---------------- remember tranSPose
		CLR.W	trk_soffset(A5)		;sample offset
		CLR.B	trk_miscflags(A5)		;misc.
		.noinstnum:
		ADDQ.W	#1,D7
	IFNE INSTR_TRACKING				; ## KONEY MOD ##
		ADDQ	#2,A2			; KONEY: TRACK INSTR#
	ENDC					; ## KONEY MOD ##
		CMP.W	playtracks-DB(A6),D7
		BLT	.plr_loop0
	IFNE INSTR_TRACKING				; ## KONEY MOD ##
	IFEQ OPTM_INSTR_TRACKING
		MOVEM.L	(SP)+,A2
	ENDC
	IFNE OPTM_INSTR_TRACKING
		MOVE.L	(SP)+,A2
	ENDC
	ENDC					; ## KONEY MOD ##
	IFNE OPTM_UNROLL_TRACKS
		.plr_rddone:
	ENDC
	IFNE FASTDOFX
		ST	dofx_dirty-DB(A6)		;row: recheck DoFX fast path | OPTM
	ENDC
		BSR.W	DoPreFXLoop
	; -------- NOTE PLAYING LOOP ---------------------------------------------
	IFNE OPTM_UNROLL_TRACKS
		CMP.W	#4,playtracks-DB(A6)	;unrolled code is for 4 tracks only | OPTM
		BNE.W	.plr_playloop
	IFNE OPT_PREFX_ON
		.plr_play4:
	ENDC
	IFEQ OPT_NB_ON
		OPT_PLAYTRK	0			;unrolled | OPTM
		OPT_PLAYTRK	1
		OPT_PLAYTRK	2
		OPT_PLAYTRK	3
	ELSE
	; -------- OPTM_NOTE_BATCH: the row's channels stopped at once, then played | OPTM
		MOVEQ	#0,D1			;channels _PlayNote stops | OPTM
		MOVEQ	#0,D6			;table notes | other notes << 16 | OPTM
		MOVEQ	#0,D7			;longest old period stopped | OPTM
		OPT_NB1	0,2	; | OPTM
		OPT_NB1	1,3	; | OPTM
		OPT_NB1	2,4	; | OPTM
		OPT_NB1	3,5	; | OPTM
		MOVE.W	D6,D0	; | OPTM
		OR.B	D1,D0			;all channels to stop | OPTM
		BEQ.W	.plr_nb3			;none to stop | OPTM
		MOVE.W	D0,$dff096		;stop these channels (DMAcon) | OPTM
	IFNE OPTM_DMA_WAIT
		MOVE.L	$dff004,DMAoffpos-DB(A6)	;time-stamp the stop | OPTM
	IFEQ OPTM_DMA_IRQ
		ST	DMAoffpend-DB(A6)		;_StartDMA must wait | OPTM
	ELSE
		OR.W	D0,DMAoffmsk-DB(A6)		;stopped channels: wait, latch | OPTM
	ENDC
	IFNE OPTM_DMA_FASTEND
		CMP.W	#448,D7			;D7 = longest old period of pass 1 | OPTM
		BHI.W	.plr_nbfe			;a low note: end its word fast | OPTM
		.plr_nbfr:
	ENDC
	ENDC
		MOVE.B	D1,DMAprestop-DB(A6)	;_PlayNote: don't stop them again | OPTM
		TST.B	D6	; | OPTM
		BEQ.W	.plr_nbper			;no table note | OPTM
		OR.W	D6,DMAonmsk-DB(A6)		;(_PlayNote sets the others) | OPTM
		LEA	_periodtable+32-DB(A6),A1	; | OPTM
	IFNE OPT_NB_WRAP
		LEA	notewrap(PC),A3		; | OPTM
	ENDC
		OPT_NB2	0,2	; | OPTM
		OPT_NB2	1,3	; | OPTM
		OPT_NB2	2,4	; | OPTM
		OPT_NB2	3,5	; | OPTM
		.plr_nbper:
	IFNE OPTM_DMA_WAIT
		CMP.W	DMAoffper-DB(A6),D7	; | OPTM
		BLS.S	.plr_nbp0	; | OPTM
		MOVE.W	D7,DMAoffper-DB(A6)		;longest so far | OPTM
		.plr_nbp0:
	; D7.W must be < 256 at .plr_playdone (as the track # of OPT_PLAYTRK):
	; AdvSngPtr's MMD0 hold check loads only D7.B, then MULU D7 / DBF D7 | OPTM
		MOVEQ	#0,D7			;(the period is in DMAoffper now) | OPTM
	ENDC
		.plr_nb3:
	IFEQ OPT_NBHY
		CMP.L	#$10000,D6	; | OPTM
		BCS.W	.plr_playdone		;no other note | OPTM
		SWAP	D6			;pass 3: other notes | OPTM
	ELSE
	; -------- OPTM_NB_HYBRID: after the SWAP bits 0-3 = other notes, 4-7 = table
	; hybrids; the hybrids first, inline | OPTM
		SWAP	D6			;pass 3: other notes, hybrids | OPTM
		TST.W	D6	; | OPTM
		BEQ.W	.plr_playdone		;no other note | OPTM
		CMP.B	#$10,D6			;hybrid notes? | OPTM
		BCS.W	.plr_nb3o			;no | OPTM
		LEA	_periodtable+32-DB(A6),A1	; | OPTM
	IFNE OPT_NB_WRAP
		LEA	notewrap(PC),A3		; | OPTM
	ENDC
		OPT_NBHY	0,2	; | OPTM
		OPT_NBHY	1,3	; | OPTM
		OPT_NBHY	2,4	; | OPTM
		OPT_NBHY	3,5	; | OPTM
		AND.B	#$0F,D6			;other notes? | OPTM
		BEQ.W	.plr_nb3e			;no: only DMAprestop to clear | OPTM
		.plr_nb3o:
	ENDC
		OPT_NB3	0	; | OPTM
		OPT_NB3	1	; | OPTM
		OPT_NB3	2	; | OPTM
		OPT_NB3	3	; | OPTM
	IFNE OPT_NBHY
		.plr_nb3e:
	ENDC
		CLR.B	DMAprestop-DB(A6)		;later notes (fx) stop as usual | OPTM
	ENDC
	IFEQ OPT_NB_ON*OPTM_DMA_WAIT*OPTM_DMA_FASTEND
		BRA.S	.plr_playdone
	ELSE
		BRA.W	.plr_playdone		;(same time as .S) | OPTM
	; -------- OPTM_DMA_FASTEND, OPTM_NOTE_BATCH: the channels of pass 1 (D1)
	; that play a period above 448 get AUDxPER = 124, as in OPT_OFFPER. Then
	; D7 = 449 (the pass 1 periods are known). Keeps D1-D6. | OPTM
		.plr_nbfe:
		MOVE.B	D1,D0			;pass 1 channels stopped | OPTM
		LEA	t03d-DB(A6),A5		; | OPTM
		LEA	$dff0a6,A0		;AUD0PER | OPTM
		.plr_nbfl:
		LSR.B	#1,D0
		BCC.S	.plr_nbfn			;not stopped | OPTM
		MOVE.W	trk_prevper(A5),D7		;old period | OPTM
	IFNE SYNTH
		TST.L	trk_synthptr(A5)
		BEQ.S	.plr_nbfc
		CMP.W	trk_newper(A5),D7		;synth: the period last pushed | OPTM
		BCC.S	.plr_nbfc
		MOVE.W	trk_newper(A5),D7		; | OPTM
		.plr_nbfc:
	ENDC
		CMP.W	#448,D7
		BLS.S	.plr_nbfn			; | OPTM
		MOVE.W	#124,(A0)			;2nd byte of its last word at 124 | OPTM
		CMP.W	DMAoffbig-DB(A6),D7
		BLS.S	.plr_nbfn
		MOVE.W	D7,DMAoffbig-DB(A6)		;longest fast-ended period | OPTM
		.plr_nbfn:
		LEA	T03SZ(A5),A5		; | OPTM
		LEA	16(A0),A0			; | OPTM
		TST.B	D0
		BNE.S	.plr_nbfl
		MOVE.L	$dff004,DMAfepos-DB(A6)	;beam after the writes | OPTM
		MOVE.W	#449,D7			;exact wait in _DMAWaitOff | OPTM
		BRA.W	.plr_nbfr
	ENDC
		.plr_playloop:
	ENDC
		MOVEQ	#0,D7
		LEA	trackdataptrs-DB(A6),A1
		.plr_loop2:
		MOVEA.L	(A1)+,A5
		TST.B	trk_fxtype(A5)
		BNE.S	.plr_loop2_end
		MOVE.B	trk_currnote(A5),D1
		BEQ.S	.plr_loop2_end
	; ---------------- play
	IFEQ OPTM_NOTE_LOOP_REGS*(1-IFFMOCT)
		MOVE.L	A1,-(SP)
	ENDC
	IFNE OPTM_NOTE_LOOP_REGS*(1-IFFMOCT)
		MOVE.L	A1,D6			;D6 unused by _PlayNote w/o IFFMOCT | OPTM
	ENDC
		EXT.W	D1
		MOVEQ	#0,D3
		MOVE.B	trk_previnstr(A5),D3		;instr #
		MOVEA.L	trk_previnstra(A5),A3		;instr data ADDress
		MOVE.B	trk_inithold(A5),trk_noteoffcnt(A5)	;initialize hold
		BNE.S	.plr_nohold0			;not 0 -> OK
		ST	trk_noteoffcnt(A5)			;0 -> hold = 0xff (-1)
	; ---------------- AND finally:
		.plr_nohold0:
		BSR	_PlayNote				;play it
	IFEQ OPTM_NOTE_LOOP_REGS*(1-IFFMOCT)
		MOVE.L	(SP)+,A1
	ENDC
	IFNE OPTM_NOTE_LOOP_REGS*(1-IFFMOCT)
		MOVEA.L	D6,A1
	ENDC
		.plr_loop2_end:
		ADDQ.W	#1,D7
		CMP.W	playtracks-DB(A6),D7
		BLT.S	.plr_loop2
	IFNE OPT_ADVF
		BRA.S	.plr_advf
		.plr_advslow:			;not the next line: original code | OPTM
		BSR.W	AdvSngPtr\.asp_2		;(after its fxplineblk store) | OPTM
		BRA.W	.nonewnote
	ENDC
	IFNE OPTM_UNROLL_TRACKS
		.plr_playdone:
	ENDC
	; -------- THE REST... ---------------------------------------------------
	IFNE OPT_ADVF
	; -------- OPTM_ADV_FAST: tracking and AdvSngPtr inline when the next row
	; is the next line of the same block (same tests and stores as AdvSngPtr,
	; .plr_advlinenum and .plr_nextline), else the original AdvSngPtr.
		.plr_advf:
		MOVE.L	mmd_pblock(A2),D0		;block:line of this row | OPTM
	IFNE SONG_POS_TRACKING
	IFEQ OPTM_DB_RELATIVE
		MOVE.W	mmd_pseqnum(A2),MED_SONG_POS	;SONG POSITION | OPTM
	ELSE
		MOVE.W	mmd_pseqnum(A2),MED_SONG_POS-DB(A6)	;SONG POSITION | OPTM
	ENDC
	ENDC
	IFNE BLOCK_LINE_TRACKING
	IFEQ OPTM_DB_RELATIVE
		MOVE.W	D0,MED_BLOCK_LINE		;LINE POSITION | OPTM
	ELSE
		MOVE.W	D0,MED_BLOCK_LINE-DB(A6)	;LINE POSITION | OPTM
	ENDC
	ENDC
		MOVE.L	D0,fxplineblk-DB(A6)	;store pline/block for fx | OPTM
		TST.L	nextblock-DB(A6)		;+ nxtnoclrln, nextblockline: set? | OPTM
		BNE.S	.plr_advslow
		ADDQ.W	#1,D0			;advance line number | OPTM
		CMP.W	numlines-DB(A6),D0 		;advance block? | OPTM
		BHI.S	.plr_advslow
	IFNE PLAYMMD0
		CMP.B	#'1',3(A2)
		BLT.S	.plr_advslow		;MMD0: original code | OPTM
	ENDC
	IFNE HOLD
		CMP.W	#4,playtracks-DB(A6)	;unrolled hold check: 4 tracks | OPTM
		BNE.S	.plr_advslow		;others: original code | OPTM
	ENDC
	IFNE STEP_SEQ
	IFEQ OPTM_DB_RELATIVE
		MOVE.W	MED_STEPSEQ_POS,D1		;UPDATE STEPSEQUENCER | OPTM
	ELSE
		MOVE.W	MED_STEPSEQ_POS-DB(A6),D1	;UPDATE STEPSEQUENCER | OPTM
	ENDC
		ADDQ.W	#1,D1			;INCREASE STEPSEQ | OPTM
		ANDI.W	#$F,D1			;POSITION (0-15 = 16 LEDS) | OPTM
	IFEQ OPTM_DB_RELATIVE
		MOVE.W	D1,MED_STEPSEQ_POS		; | OPTM
	ELSE
		MOVE.W	D1,MED_STEPSEQ_POS-DB(A6)	; | OPTM
	ENDC
	ENDC
		MOVE.W	D0,mmd_pline(A2)		;set new line number | OPTM
		MOVE.L	D0,rc_key-DB(A6)		;block:line of the next row | OPTM
	IFEQ OPT_ROWDFX
		MOVE.L	rowptr-DB(A6),D1
		ADD.L	rowstride-DB(A6),D1		;next line of the block | OPTM
		MOVE.L	D1,rowptr-DB(A6)		;row of the next row tick | OPTM
	IFNE HOLD
		MOVEA.L	D1,A3			;next row | OPTM
		BSR.W	AdvSngPtr\.asp_hold	;its 4 track hold check | OPTM
	ENDC
	ELSE
	; -------- OPTM_ROW_DOFX: this row was read by a 4-track path (HOLD=1:
	; checked above; HOLD=0: checked here), which filled the DoFX cache with
	; this row = fxplineblk: DoFX's fast path holds, enter it at its row tick
	; entry (as .dofx_check would find). Hold check of the next row inline. | OPTM
		MOVEA.L	rowptr-DB(A6),A3			; | OPTM
		ADDA.L	rowstride-DB(A6),A3	;next line of the block | OPTM
		MOVE.L	A3,rowptr-DB(A6)		;row of the next row tick | OPTM
	IFNE HOLD
		MOVE.B	msng_tempo2(A4),D3		;interrupts/note | OPTM
		OPT_HOLDCHKI	0			;its 4 track hold check, inline | OPTM
		OPT_HOLDCHKI	1			; | OPTM
		OPT_HOLDCHKI	2			; | OPTM
		OPT_HOLDCHKI	3			; | OPTM
	ELSE
		CMP.W	#4,playtracks-DB(A6)	;DoFX row entry: 4 tracks only | OPTM
		BNE.S	.nonewnote		;(row read by the old loops) | OPTM
	ENDC
		MOVEQ	#0,D3			;counter: row tick (CLR.B above) | OPTM
		BSR.W	DoFX\.dofx_row4		;DoFX fast path, row tick | OPTM
		BRA.S	.plr_endfx			; | OPTM
	ENDC
	ELSE
	IFNE SONG_POS_TRACKING
	IFEQ OPTM_DB_RELATIVE
		MOVE.W	mmd_pseqnum(A2),MED_SONG_POS	;SONG POSITION | KONEY
	ENDC
	IFNE OPTM_DB_RELATIVE
		MOVE.W	mmd_pseqnum(A2),MED_SONG_POS-DB(A6)	;SONG POSITION | OPTM
	ENDC
	ENDC
	IFNE BLOCK_LINE_TRACKING
	IFEQ OPTM_DB_RELATIVE
		MOVE.W	mmd_pline(A2),MED_BLOCK_LINE	;LINE POSITION | KONEY
	ENDC
	IFNE OPTM_DB_RELATIVE
		MOVE.W	mmd_pline(A2),MED_BLOCK_LINE-DB(A6)	;LINE POSITION | OPTM
	ENDC
	ENDC
		BSR.W	AdvSngPtr
	ENDC
		.nonewnote:
	IFEQ FASTDOFX
		BSR.W	DoFX
	ELSE
		MOVEQ	#0,D3			;counter, as DoFX loads it | OPTM
		MOVE.B	mmd_counter(A2),D3
		.nonewnote_fx:
		BSR.W	DoFX\.dofx_cnt		;D3 = counter | OPTM
	ENDC
		.plr_endfx:
	IFEQ OPTM_DMA_IRQ
		BSR	_StartDMA			;turn on DMA
	ELSE
		MOVE.W	DMAonmsk-DB(A6),D0		;any channel to start? | OPTM
		BEQ.S	.plr_exit
		BSR	_StartDMA\.SDMA_on		;turn on DMA, D0 = mask | OPTM
	ENDC
		.plr_exit:
	IFNE OPTM_RASTER_INLINE*SHOW_RASTER_USAGE*(1-RASTER_A6)
		MOVEA.L	A6,A1			;DB for the raster monitor below | OPTM
	ENDC
	IFEQ OPTM_INT_ENTRY
		MOVEM.L	(SP)+,D2-D7/A2-A6
	ENDC
	IFNE OPTM_INT_ENTRY
	IFNE CIAB|VBLANK
		MOVEM.L	(SP)+,D2-D7/A2-A4		;must match entry | OPTM
	ENDC
	IFEQ CIAB|VBLANK
		MOVEM.L	(SP)+,D2-D7/A2-A6		;must match entry | OPTM
	ENDC
		.plr_quickexit:			;early exit, nothing saved | OPTM
	ENDC
	IFNE SHOW_RASTER_USAGE
	IFEQ OPTM_RASTER_INLINE
		MOVE.L	$DFF004,D0		; VPOSR+VHPOSR at exit | KONEY
		BSR.S	_RasterUsageEnd
	ELSE
		MOVE.L	$DFF004,D0		;VPOSR+VHPOSR at exit | OPTM
	IFNE RASTER_A6
		.plr_qexitback:
		OPT_RASTEREND	A6		;A6 = DB (quick exits: .plr_qexitA6) | OPTM
	ELSE
		OPT_RASTEREND	A1		;A1 = DB | OPTM
	ENDC
	ENDC
	ENDC
	IFNE VBLANK
		MOVEQ	#0,D0
	ENDC
		RTS
	IFNE RASTER_A6*(1-OPT_QXNEAR)
		.plr_qexitA6:			;quick exit: DB is in A1 | OPTM
		MOVE.L	$DFF004,D0		;VPOSR+VHPOSR at exit (first) | OPTM
		MOVEA.L	A1,A6			;(A6 is scratch for exec servers) | OPTM
		BRA.S	.plr_qexitback
	ENDC
	IFNE OPTM_ROW_CURSOR|OPTM_CACHE_ROW_PTRS
	; -------- OPTM: line beyond the block (1Dxx to a shorter block): the notes
	; come from the last line (A3, GetNoteDataAddr clamps), the commands from
	; the line itself (GetCmdPointer does not clamp): rowptr = that line, for
	; DoPreFXLoop and the DoFX cache. D0 = line.
		.plr_rcclamp:
		MOVE.W	D0,D2
	IFNE OPTM_ROW_CURSOR
		MOVEA.L	dims_blk-DB(A6),A0		;this block (StoreBlockDims) | OPTM
	ELSE
		MOVE.W	mmd_pblock(A2),D0
		BSR.W	GetBlockAddr		;this block | OPTM
	ENDC
	IFNE PLAYMMD0
		CMP.B	#'1',3(A2)
		BLT.S	.plr_rcclmmd0
	ENDC
		MULU	(A0),D2			;as GetCmdPointer | OPTM
		ADD.L	D2,D2
		ADD.L	D2,D2
		LEA	8(A0,D2.L),A0
		MOVE.L	A0,rowptr-DB(A6)		;unclamped row | OPTM
	IFNE OPT_ROWF
		BRA.W	.plr_rfold		;notes: A3, commands: rowptr | OPTM
	ELSE
		BRA.W	.plr_rcdone
	ENDC
	IFNE PLAYMMD0
		.plr_rcclmmd0:
		MOVEQ	#0,D0			;as GetCmdPtrMMD0 | OPTM
		MOVE.B	(A0),D0
		MULU	D0,D2
		MOVE.W	D2,D0
		ADD.W	D2,D2
		ADD.W	D0,D2
		LEA	2(A0,D2.L),A0
		MOVE.L	A0,rowptr-DB(A6)		;unclamped row | OPTM
	IFNE OPT_ROWF
		BRA.W	.plr_rfold		;MMD0 | OPTM
	ELSE
		BRA.W	.plr_rcdone
	ENDC
	ENDC
	ENDC
	IFNE OPT_PREP
	; -------- OPTM_ROW_PREP: effect tick: DoFX, then prepare the next row if
	; AdvSngPtr left none (block change or line jump), see RowPrep. On the
	; middle effect tick: with 2+ ticks per frame the first one often shares
	; a frame with the row tick before it. | OPTM
		.plr_fxprep:
		TST.B	rc_prep-DB(A6)
	IFEQ FASTDOFX
		BEQ.W	.nonewnote		;nothing to prepare | OPTM
	ELSE
		BEQ.W	.nonewnote_fx		;nothing to prepare | OPTM
	ENDC
		MOVE.B	msng_tempo2(A4),D0		;not next to a row tick: in the | OPTM
		LSR.B	#1,D0			;middle of the row (counter >= | OPTM
		CMP.B	D0,D3			;tempo2 / 2), D3 = counter | OPTM
	IFEQ FASTDOFX
		BCS.W	.nonewnote		;not yet | OPTM
		BSR.W	DoFX
	ELSE
		BCS.W	.nonewnote_fx		;not yet | OPTM
		BSR.W	DoFX\.dofx_cnt		;D3 = counter | OPTM
	ENDC
		SF	rc_prep-DB(A6)
		BSR.W	RowPrep			;after DoFX: same register writes | OPTM
		BRA.W	.plr_endfx
	ENDC

	IFNE SHOW_RASTER_USAGE*(1-OPTM_RASTER_INLINE)
; -------- _RasterUsageEnd: rasterlines used by this pass ---------------
; Measures elapsed time, not absolute position, so it works whatever the
; start vpos is (CIA timing). Masking VPOSR:VHPOSR with $1FFFF gives
; V8-V0:H8-H1 = vpos*256+hpos, so the difference is already 8.8 fixed
; point lines (hpos only reaches $E3, error < 0.12 line). No MUL/DIV.
; With CIA timing the calls per frame are not 1 (often 2-10), so they are
; added up and the total is stored when the vsync counter (CIA-A TOD) moves:
; LAST/AVG/PEAK are always lines per FRAME, comparable with VBLANK timing.
; args:	D0 = VPOSR:VHPOSR read at exit	scratches: D0, D1
_RasterUsageEnd:
		MOVE.L	MED_RASTER_T0,D1
		AND.L	#$1FFFF,D0
		AND.L	#$1FFFF,D1
		SUB.L	D1,D0
		BPL.S	.nowrap
	IFNE OPTM_RASTER_TEAR
		SUB.L	#$10000,D1		;entry - line 256 (see OPT_RASTEREND) | OPTM
		BCS.S	.ru_vlo
		CMP.L	#16,D1
		BCC.S	.ru_vfr
		.ru_vtorn:
		ADD.L	#$10000,D0		;torn read: +256 lines | OPTM
		BRA.S	.nowrap
		.ru_vlo:
		ADD.L	#$10000,D1
		ADD.L	D0,D1
		CMP.L	#16,D1
		BCS.S	.ru_vtorn
		.ru_vfr:
	ENDC
		ADD.L	#RASTER_FRAME_LINES<<8,D0	; crossed end of frame
		.nowrap:
	IFNE CIAB
		MOVE.B	$BFE801,D1		; TOD low byte: +1 every frame
		CMP.B	MED_RASTER_TOD,D1
		BNE.S	.newframe
		ADD.W	D0,MED_RASTER_SUM		; same frame: just add
		BCC.S	.sumok
		MOVE.W	#$FFFF,MED_RASTER_SUM
		.sumok:
		RTS
		.newframe:
		MOVE.B	D1,MED_RASTER_TOD
		MOVE.W	MED_RASTER_SUM,D1		; total of the frame just ended
		MOVE.W	D0,MED_RASTER_SUM		; first call of the new one
		MOVE.W	D1,D0
	ENDC
		MOVE.W	D0,MED_RASTER_LAST
		CMP.W	MED_RASTER_PEAK,D0
		BLS.S	.nopeak
		MOVE.W	D0,MED_RASTER_PEAK
		.nopeak:
		SUB.W	MED_RASTER_AVG,D0		; avg += (last-avg)/16
		ASR.W	#4,D0
		ADD.W	D0,MED_RASTER_AVG
		RTS
	ENDC

	IFNE OPTM_ROW_CURSOR*HOLD
; -------- OPTM_ROW_CURSOR: hold check of one track, \1 = track #, A3 = row
; (MMD1/2), D3 = tempo2. Same tests as .plr_chkhold. | OPTM
OPT_HOLDCHK:	MACRO
		TST.B	t03d+\1*T03SZ+trk_noteoffcnt-DB(A6)	;hold?? | OPTM
		BMI.S	.hc_end\@			;no. | OPTM
		MOVE.B	4*\1(A3),D1		;get the 1st byte.. | OPTM
		BNE.S	.hc_note\@
		MOVE.B	4*\1+1(A3),D0
		AND.B	#$3F,D0
		BEQ.S	.hc_end\@			;don't hold | OPTM
		BRA.S	.hc_add\@
		.hc_note\@:
		AND.B	#$7f,D1			;note?? | OPTM
		BEQ.S	.hc_add\@			;no, cont hold.. | OPTM
		MOVE.B	4*\1+2(A3),D1
		SUBQ.B	#3,D1			;is there commAND 3 (slide) | OPTM
		BNE.S	.hc_end\@			;no -> end holding | OPTM
		.hc_add\@:
		ADD.B	D3,t03d+\1*T03SZ+trk_noteoffcnt-DB(A6)	;continue holding... | OPTM
		.hc_end\@:
		ENDM
	ENDC

	; AND advance song pointers
AdvSngPtr:
		MOVE.L	mmd_pblock(A2),fxplineblk-DB(A6) ;store pline/block for fx
	IFNE OPT_ADVF
		.asp_2:				;(_IntHandler: fxplineblk stored) | OPTM
	ENDC
		MOVE.W	nextblockline-DB(A6),D1
		BEQ.S	.plr_advlinenum
		CLR.W	nextblockline-DB(A6)
		SUBQ.W	#1,D1
		BRA.S	.plr_linenumset
		.plr_advlinenum:
		MOVE.W	mmd_pline(A2),D1		;get current line #
		ADDQ.W	#1,D1			;advance line number
	IFNE STEP_SEQ
	IFEQ OPTM_DB_RELATIVE
		MOVE.W	MED_STEPSEQ_POS,D0		; UPDATE STEPSEQUENCER
	ENDC
	IFNE OPTM_DB_RELATIVE
		MOVE.W	MED_STEPSEQ_POS-DB(A6),D0	; UPDATE STEPSEQUENCER | OPTM
	ENDC
		ADDQ.W	#1,D0			; INCREASE STEPSEQ | KONEY
		ANDI.W	#$F,D0			; POSITION (0-15 = 16 LEDS)
	IFEQ OPTM_DB_RELATIVE
		MOVE.W	D0,MED_STEPSEQ_POS		; QUICKER TO DO HERE
	ENDC
	IFNE OPTM_DB_RELATIVE
		MOVE.W	D0,MED_STEPSEQ_POS-DB(A6)	; QUICKER TO DO HERE | OPTM
	ENDC
	ENDC
	IFNE OPTM_ROW_CURSOR
		CMP.W	numlines-DB(A6),D1 		;advance block? | OPTM
		BHI.S	.plr_chgblock		;yes. | OPTM
		TST.B	nextblock-DB(A6)		;commAND F00/1Dxx? | OPTM
		BEQ.W	.plr_nextline		;no: same block, next line | OPTM
		BRA.S	.plr_chgblock
	ENDC
		.plr_linenumset:
		CMP.W	numlines-DB(A6),D1 		;advance block?
		BHI.S	.plr_chgblock		;yes.
		TST.B	nextblock-DB(A6)		;commAND F00/1Dxx?
		BEQ.W	.plr_nochgblock		;no, don't change block
	; -------- CHANGE BLOCK? -------------------------------------------------
		.plr_chgblock:
		TST.B	nxtnoclrln-DB(A6)
		BNE.S	.plr_noclrln
		MOVEQ	#0,D1			;cLEAr line number
		.plr_noclrln:
		TST.W	mmd_pstate(A2)		;play block or play song
		BPL.W	.plr_nonewseq		;play block only...
	IFEQ OPTM_FIXED_FORMAT
		CMP.B	#'2',3(A2)		;MMD2?
		BNE.S	.plr_noMMD2_0
	ENDC
	IFNE OPTM_FIXED_FORMAT-1
	; ********* BELOW CODE FOR MMD2 ONLY ************************************
	; -------- CHANGE SEQUENCE -----------------------------------------------
		.plr_skipseq:
		MOVE.W	mmd_pseq(A2),D0		;actually stored as << 2
		MOVEA.L	msng_pseqs(A4),A1		;ptr to playseqs
		MOVEA.L	0(A1,D0.W),A0		;A0 = ptr to curr PlaySeq
		MOVE.W	mmd_pseqnum(A2),D0		;get play sequence number
		TST.B	nextblock-DB(A6)
		BMI.S	.plr_noadvseq		;Bxx sets nextblock to -1
		ADDQ.W	#1,D0			;advance sequence number
		.plr_noadvseq:
		CMP.W	40(A0),D0			;is this the highest seq number??
		BLT.S	.plr_notagain		;no.
	; -------- CHANGE SECTION ------------------------------------------------
		MOVE.W	mmd_psecnum(A2),D0		;get section number
		ADDQ.W	#1,D0			;increase..
		CMP.W	msng_songlen(A4),D0		;highest section?
		BLT.S	.plr_nohisec
		MOVEQ	#0,D0			;yes.
		.plr_nohisec:
		MOVE.W	D0,mmd_psecnum(A2)		;push back.
		ADD.W	D0,D0
		MOVEA.L	msng_sections(A4),A0	;section table
		MOVE.W	0(A0,D0.W),D0		;new playseqlist number
		ADD.W	D0,D0
		ADD.W	D0,D0
		MOVE.W	D0,mmd_pseq(A2)
		MOVEA.L	0(A1,D0.W),A0		;A0 = ptr to new PlaySeq
		MOVEQ	#0,D0			;playseq OFFSET = 0
	; -------- FETCH BLOCK NUMBER FROM SEQUENCE ------------------------------
		.plr_notagain:
		MOVE.W	D0,mmd_pseqnum(A2)		;remember new playseq pos
	IFNE START_POS
	IFEQ OPTM_DB_RELATIVE
		CMP.W	MED_START_POS,D0		;START_POS REACHED? | KONEY
	ENDC
	IFNE OPTM_DB_RELATIVE
		CMP.W	MED_START_POS-DB(A6),D0	;START_POS REACHED? | OPTM
	ENDC
		BLO.S	.plr_chgblock		;GO INCREMENT AGAIN | KONEY
	IFEQ OPTM_DB_RELATIVE
		MOVE.W	#0,MED_START_POS		;SAVE START POSITION | KONEY
	ENDC
	IFNE OPTM_DB_RELATIVE
		MOVE.W	#0,MED_START_POS-DB(A6)	;SAVE START POSITION | OPTM
	ENDC
	ENDC
		ADD.W	D0,D0
		MOVE.W	42(A0,D0.W),D0		;get number of the block
		BPL.S	.plr_changeblk		;NEG. values for future expansion
		BRA.S	.plr_skipseq		;(skip them)
	ENDC
	IFNE OPTM_FIXED_FORMAT-2
	; ********* BELOW CODE FOR MMD0/MMD1 ONLY *******************************
		.plr_noMMD2_0:
		MOVE.W	mmd_pseqnum(A2),D0		;get play sequence number
		TST.B	nextblock-DB(A6)
		BMI.S	.plr_noadvseq_b		;Bxx sets nextblock to -1
		ADDQ.W	#1,D0			;advance sequence number
		.plr_noadvseq_b:
		CMP.W	msng_songlen(A4),D0		;is this the highest seq number??
		BLT.S	.plr_notagain_b		;no.
		MOVEQ	#0,D0			;yes: restart song
		.plr_notagain_b:
		MOVE.B	D0,mmd_pseqnum+1(A2)	;remember new playseq-#
	IFNE START_POS
	IFEQ OPTM_DB_RELATIVE
		CMP.W	MED_START_POS,D0		;START_POS REACHED? | KONEY
	ENDC
	IFNE OPTM_DB_RELATIVE
		CMP.W	MED_START_POS-DB(A6),D0	;START_POS REACHED? | OPTM
	ENDC
		BLO.W	.plr_chgblock		;GO INCREMENT AGAIN | KONEY
	IFEQ OPTM_DB_RELATIVE
		MOVE.W	#0,MED_START_POS		;SAVE START POSITION | KONEY
	ENDC
	IFNE OPTM_DB_RELATIVE
		MOVE.W	#0,MED_START_POS-DB(A6)	;SAVE START POSITION | OPTM
	ENDC
	ENDC
		LEA	msng_playseq(A4),A0		;offset of sequence table
		MOVE.B	0(A0,D0.W),D0		;get number of the block
	ENDC
	; ********* BELOW CODE FOR BOTH FORMATS *********************************
		.plr_changeblk:
	IFNE CHECK
		CMP.W	msng_numblocks(A4),D0	;beyond last block??
		BLT.S	.plr_nolstblk		;no..
		MOVEQ	#0,D0			;play block 0
	;IFNE STOP_AT_END
		;BRA.W	_RemPlayer		;STOP MUSIC | KONEY
	;ENDC
	ENDC
		.plr_nolstblk:
		MOVE.W	D0,mmd_pblock(A2)		;store block number
		.plr_nonewseq:
		CLR.W	nextblock-DB(A6)		;cLEAr this if F00 set it
	; ------------------------------------------------------------------------
		.plr_nochgblock:
		MOVE.W	D1,mmd_pline(A2)		;set new line number
	IFNE OPTM_ROW_CURSOR
		MOVEQ	#-1,D0			;no row prepared (yet) for the | OPTM
		MOVE.L	D0,rc_key-DB(A6)		;next row tick | OPTM
		MOVE.L	D0,rc_key2-DB(A6)
	ENDC
	IFNE OPT_PREP
	IFNE PLAYMMD0
		CMP.B	#'1',3(A2)
		BLT.S	.plr_noprep		;MMD0: no row cursor | OPTM
	ENDC
		ST	rc_prep-DB(A6)		;RowPrep on an effect tick of this row | OPTM
		.plr_noprep:
	ENDC
	IFNE HOLD
		LEA	trackdataptrs-DB(A6),A5
		MOVE.W	mmd_pblock(A2),D0		;pblock
		BSR.W	GetBlockAddr
		MOVE.W	mmd_pline(A2),D0		;play line
		MOVE.B	msng_tempo2(A4),D3		;interrupts/note
	IFNE PLAYMMD0
		CMP.B	#'1',3(A2)
		BGE.S	.plr_mmD1_2
		MOVE.B	(A0),D7			;# of tracks
		MOVE.W	D0,D1
		ADD.W	D0,D0			;D0 * 2
		ADD.W	D1,D0			;+ D0 = D0 * 3
		MULU	D7,D0
		LEA	2(A0,D0.W),A3
		CMP.B	#MAX_NUMTRACKS,D7		;no struct for the others
		BLS.S	.plr_hldtrkokb
		MOVEQ	#MAX_NUMTRACKS,D7
		.plr_hldtrkokb:
		SUBQ.B	#1,D7
		.plr_chkholdb:
		MOVEA.L	(A5)+,A1			;track data
		TST.B	trk_noteoffcnt(A1)		;hold??
		BMI.S	.plr_holdendb		;no.
		MOVE.B	(A3),D1			;get the 1st byte..
		BNE.S	.plr_holD1b
		MOVE.B	1(A3),D1
		AND.B	#$f0,D1
		BEQ.S	.plr_holdendb		;don't hold
		BRA.S	.plr_holD2b
		.plr_holD1b:
		AND.B	#$3f,D1			;note??
		BEQ.S	.plr_holD2b		;no, cont hold..
		MOVE.B	1(A3),D1
		AND.B	#$0f,D1			;get cmd
		SUBQ.B	#3,D1			;is there commAND 3 (slide)
		BNE.S	.plr_holdendb		;no -> end holding
		.plr_holD2b:
		ADD.B	D3,trk_noteoffcnt(A1)	;continue holding...
		.plr_holdendb:
		ADDQ.L	#3,A3			;next note
		DBF	D7,.plr_chkholdb
		RTS
		.plr_mmD1_2:
	ENDC
		MOVE.W	(A0),D7			;# of tracks
		ADD.W	D0,D0
		ADD.W	D0,D0			;D0 = D0 * 4
		MULU	D7,D0
		LEA	8(A0,D0.L),A3
	IFNE OPTM_ROW_CURSOR
		CMP.W	2(A0),D1			;line beyond the block? (D1 = line) | OPTM
		BHI.S	.plr_rcnone		;GetNoteDataAddr clamps it: no cursor | OPTM
		MOVE.L	A3,rowptr-DB(A6)		;row of the next row tick | OPTM
		MOVE.L	A0,rc_blk-DB(A6)
		MOVE.L	mmd_pblock(A2),rc_key2-DB(A6)
	; -------- OPTM: new block: store its dims now (not on the next row tick)
	; when the effects ticks left of this row see no change: DoFX only reads
	; playtracks and numpages, numtracks/numlines/rowstride/pagetbl are read
	; on row ticks only. (A DoFX StoreBlockDims call sets dims_blk back.)
		CMPA.L	dims_blk-DB(A6),A0
		BEQ.S	.plr_rcnone		;same block | OPTM
		MOVE.W	(A0),D0			;numtracks | OPTM
		CMP.W	#MAX_NUMTRACKS,D0
		BLS.S	.plr_rcptrk
		MOVEQ	#MAX_NUMTRACKS,D0
		.plr_rcptrk:
		CMP.W	playtracks-DB(A6),D0
		BNE.S	.plr_rcnone		;differs: on the next row tick | OPTM
		MOVEQ	#0,D0			;numpages as StoreBlockDims | OPTM
		MOVE.L	4(A0),D1			;BlockInfo | OPTM
		BEQ.S	.plr_rc1page
		MOVEA.L	D1,A1
		MOVE.L	12(A1),D1			;BlockInfo.pagetable | OPTM
		BEQ.S	.plr_rc1page
		MOVEA.L	D1,A1
		MOVE.W	(A1),D0			;num_pages | OPTM
		.plr_rc1page:
		CMP.W	numpages-DB(A6),D0
		BNE.S	.plr_rcnone		;differs: on the next row tick | OPTM
		TST.W	D0
		BEQ.S	.plr_rcnopt
		MOVE.L	A1,pagetbl-DB(A6)		;page table (numpages > 0) | OPTM
		.plr_rcnopt:
		MOVE.L	A0,dims_blk-DB(A6)		;= StoreBlockDims, playtracks and | OPTM
		MOVE.L	(A0),numtracks-DB(A6)	;numpages are the same | OPTM
		MOVEQ	#0,D0
		MOVE.W	(A0),D0
		LSL.L	#2,D0
		MOVE.L	D0,rowstride-DB(A6)
		.plr_rcnone:
	ENDC
		CMP.W	#MAX_NUMTRACKS,D7		;no struct for the others
		BLS.S	.plr_hldtrkok
		MOVEQ	#MAX_NUMTRACKS,D7
		.plr_hldtrkok:
		SUBQ.B	#1,D7
		.plr_chkhold:
		MOVEA.L	(A5)+,A1			;track data
		TST.B	trk_noteoffcnt(A1)		;hold??
		BMI.S	.plr_holdend		;no.
		MOVE.B	(A3),D1			;get the 1st byte..
		BNE.S	.plr_holD1
		MOVE.B	1(A3),D0
		AND.B	#$3F,D0
		BEQ.S	.plr_holdend		;don't hold
		BRA.S	.plr_holD2
		.plr_holD1:
		AND.B	#$7f,D1			;note??
		BEQ.S	.plr_holD2		;no, cont hold..
		MOVE.B	2(A3),D1
		SUBQ.B	#3,D1			;is there commAND 3 (slide)
		BNE.S	.plr_holdend		;no -> end holding
		.plr_holD2:
		ADD.B	D3,trk_noteoffcnt(A1)	;continue holding...
		.plr_holdend:
		ADDQ.L	#4,A3			;next note
		DBF	D7,.plr_chkhold
	ENDC
		RTS
	IFNE OPTM_ROW_CURSOR
	; -------- OPTM: same block, next line: row address = this row + stride
	; (no GetBlockAddr/MULU). This line was not clamped by GetNoteDataAddr
	; (line+1 <= numlines), the dims stored are this block's.
		.plr_nextline:
	IFNE PLAYMMD0
		CMP.B	#'1',3(A2)
		BLT.W	.plr_nochgblock		;MMD0: original code | OPTM
	ENDC
	IFNE HOLD
		CMP.W	#4,playtracks-DB(A6)	;unrolled hold check: 4 tracks | OPTM
		BNE.W	.plr_nochgblock		;others: original code | OPTM
	ENDC
		MOVE.W	D1,mmd_pline(A2)		;set new line number | OPTM
		MOVEA.L	rowptr-DB(A6),A3
		ADDA.L	rowstride-DB(A6),A3		;next line of the block | OPTM
		MOVE.L	A3,rowptr-DB(A6)		;row of the next row tick | OPTM
		MOVE.L	mmd_pblock(A2),rc_key-DB(A6)
	IFNE HOLD
	IFNE OPT_ADVF
		.asp_hold:			;(_IntHandler: A3 = next row) | OPTM
	ENDC
		MOVE.B	msng_tempo2(A4),D3		;interrupts/note | OPTM
		OPT_HOLDCHK	0			;unrolled hold check | OPTM
		OPT_HOLDCHK	1
		OPT_HOLDCHK	2
		OPT_HOLDCHK	3
	ENDC
		RTS
	ENDC

	IFNE OPT_PREP
; -------- OPTM_ROW_PREP: row cursor (11) for the next row tick, as AdvSngPtr's
; HOLD=1 code does on the row tick: called on an effect tick (the middle one)
; after AdvSngPtr changed block or jumped (rc_prep, MMD1/2 only). The row tick
; then takes the rc_key2 path instead of GetNoteDataAddr (GetBlockAddr, MULU,
; StoreBlockDims). Dims are stored now only if DoFX sees no change (playtracks
; and numpages equal), else on the row tick (rc_key2 path). rc_key is dropped:
; rowptr is valid for rc_key2 only (as after AdvSngPtr's HOLD=1 code). | OPTM
; args: A2 = module, A6 = DB	scratches: D0, D1, A0, A1, A3
RowPrep:
		MOVE.W	mmd_pblock(A2),D0		;pblock (MMD1/2: see rc_prep) | OPTM
		BSR.W	GetBlockAddr
		MOVE.W	mmd_pline(A2),D0		;play line | OPTM
		CMP.W	2(A0),D0			;line beyond the block? | OPTM
		BHI.S	.rp_end			;GetNoteDataAddr clamps it: no cursor | OPTM
		ADD.W	D0,D0
		ADD.W	D0,D0			;D0 = D0 * 4 (as GetNoteDataAddr) | OPTM
		MULU	(A0),D0			;* numtracks | OPTM
		LEA	8(A0,D0.L),A3
		MOVEQ	#-1,D0			;rowptr is rewritten: a row in rc_key | OPTM
		MOVE.L	D0,rc_key-DB(A6)		;must miss (ext. pline write) | OPTM
		MOVE.L	A3,rowptr-DB(A6)		;row of the next row tick | OPTM
		MOVE.L	A0,rc_blk-DB(A6)
		MOVE.L	mmd_pblock(A2),rc_key2-DB(A6)
		CMPA.L	dims_blk-DB(A6),A0
		BEQ.S	.rp_end			;same block | OPTM
		MOVE.W	(A0),D0			;numtracks | OPTM
		CMP.W	#MAX_NUMTRACKS,D0
		BLS.S	.rp_ptrk
		MOVEQ	#MAX_NUMTRACKS,D0
		.rp_ptrk:
		CMP.W	playtracks-DB(A6),D0
		BNE.S	.rp_end			;differs: on the row tick | OPTM
		MOVEQ	#0,D0			;numpages as StoreBlockDims | OPTM
		MOVE.L	4(A0),D1			;BlockInfo | OPTM
		BEQ.S	.rp_1page
		MOVEA.L	D1,A1
		MOVE.L	12(A1),D1			;BlockInfo.pagetable | OPTM
		BEQ.S	.rp_1page
		MOVEA.L	D1,A1
		MOVE.W	(A1),D0			;num_pages | OPTM
		.rp_1page:
		CMP.W	numpages-DB(A6),D0
		BNE.S	.rp_end			;differs: on the row tick | OPTM
		TST.W	D0
		BEQ.S	.rp_nopt
		MOVE.L	A1,pagetbl-DB(A6)		;page table (numpages > 0) | OPTM
		.rp_nopt:
		MOVE.L	A0,dims_blk-DB(A6)		;= StoreBlockDims, playtracks and | OPTM
		MOVE.L	(A0),numtracks-DB(A6)	;numpages are the same | OPTM
		MOVEQ	#0,D0
		MOVE.W	(A0),D0
		LSL.L	#2,D0
		MOVE.L	D0,rowstride-DB(A6)
		.rp_end:
		RTS
	ENDC

; *******************************************************************
; DoPreFXLoop:	Loop AND call DoPreFX
; *******************************************************************
	IFNE OPTM_UNROLL_TRACKS
; -------- OPTM_UNROLL_TRACKS: one track of the DoPreFXLoop inner loop -----
; \1 = track #, A3 = cmd pointer, D6 = track advance, D5 = page | OPTM
OPT_PREFXTRK:	MACRO
		LEA	t03d+\1*T03SZ-DB(A6),A5	;this track's struct | OPTM
		CLR.B	trk_fxtype(A5)
	IFNE SKIP_TO_NEXT
		BTST	#6,$BFE001		;IF LMB		| KONEY
		BNE.S	.noskip\@
		MOVEQ	#$0F,D0			;MOCK A F00 CMD	| KONEY
		MOVEQ	#0,D4			;TO SKIP TO NEXT	| KONEY
		BRA.S	.doprefx_mmD0maskd\@	;BLOCK IN SEQ	| KONEY
		.noskip\@:
	ENDC
		MOVE.B	(A3),D0			;commAND #
		BEQ.S	.plr_loop1_end\@
		MOVEQ	#0,D4
		MOVE.B	1(A3),D4			;data byte
	IFNE PLAYMMD0
		CMP.B	#3,D6			;if adv == 3 -> MMD0
		BNE.S	.doprefx_mmD12mask\@
		AND.W	#$0F,D0
		BRA.S	.doprefx_mmD0maskd\@
		.doprefx_mmD12mask\@:
	ENDC
		AND.W	#$1F,D0
		.doprefx_mmD0maskd\@:
		MOVEQ	#\1,D7			;track # for DoPreFX | OPTM
		BSR.W	DoPreFX
	IFEQ OPTM_PREFX_FAST
		OR.B	D0,trk_fxtype(A5)
	ENDC
		.plr_loop1_end\@:
		ADDA.W	D6,A3			;next track...
		ENDM
	ENDC

	IFNE OPT_PREFX_ON
; -------- OPTM_PREFX_FAST: one track of DoPreFXLoop, \1 = track #, \2 = offset
; of its command in the row (A3 = track 0 cmd). An empty slot only clears
; trk_fxtype (no LEA, no ADDA). Same calls as OPT_PREFXTRK. | OPTM
OPT_PREFXF:	MACRO
		CLR.B	t03d+\1*T03SZ+trk_fxtype-DB(A6)	;| OPTM
		MOVE.B	\2(A3),D0			;commAND # | OPTM
		BEQ.S	.pf_end\@
		LEA	t03d+\1*T03SZ-DB(A6),A5	;this track's struct | OPTM
		MOVEQ	#0,D4
		MOVE.B	\2+1(A3),D4		;data byte | OPTM
		AND.W	#$1F,D0
		MOVEQ	#\1,D7			;track # for DoPreFX | OPTM
		BSR.W	DoPreFX			;(sets trk_fxtype if no play) | OPTM
		.pf_end\@:
		ENDM
	ENDC

DoPreFXLoop:
	IFNE OPT_PREFX_ON
	; -------- OPTM: 4 tracks, MMD1/2: unrolled with fixed offsets per page type
		CMP.W	#4,playtracks-DB(A6)	;checked once, not per page | OPTM
		BNE.W	.pf_orig
		.pf_4:				;(entry from _IntHandler: 4 tracks) | OPTM
	IFNE PLAYMMD0
		CMP.B	#'1',3(A2)
		BLT.W	.pf_orig			;MMD0: original code | OPTM
	ENDC
		MOVEQ	#0,D5			;commAND page count | OPTM
		MOVEQ	#4,D6			;track advance, page 0 | OPTM
		MOVEA.L	rowptr-DB(A6),A3		;row from _IntHandler | OPTM
		ADDQ.L	#2,A3			;MMD1/2: cmd = note+2 | OPTM
		MOVE.L	mmd_pblock(A2),fxcache_key-DB(A6) ;fill DoFX cache | OPTM
		MOVE.L	A3,fxcache_ptr-DB(A6)
		MOVE.W	D6,fxcache_adv-DB(A6)
		CLR.W	fxcache_top-DB(A6)		;only page 0 valid so far | OPTM
	IFEQ OPT_PFXM
		OPT_PREFXF	0,0
		OPT_PREFXF	1,4
		OPT_PREFXF	2,8
		OPT_PREFXF	3,12
		TST.W	numpages-DB(A6)
		BNE.S	.pf_pages
		RTS
		.pf_pages:
	ELSE
		MOVE.L	#PFXMASK,D3		;commands with work in DoPreFX | OPTM
		OPT_PFXF	0,0,0
		OPT_PFXF	1,4,0
		OPT_PFXF	2,8,0
		OPT_PFXF	3,12,0
		TST.W	numpages-DB(A6)
		BNE.S	.pf_pages2
		RTS
		.pf_pages2:			;(entry with D3 = PFXMASK) | OPTM
	ENDC
		MOVEQ	#1,D5
		.pf_pageloop:
	IFNE OPTM_ROW_CURSOR
		MOVE.L	rowptr-DB(A6),D2
		SUB.L	dims_blk-DB(A6),D2
		SUBQ.L	#8,D2			;line * numtracks * 4 | OPTM
		LSR.L	#1,D2			;line * numtracks * 2 | OPTM
		MOVEA.L	pagetbl-DB(A6),A0
		MOVE.W	D5,D0
		ADD.W	D0,D0
		ADD.W	D0,D0
		MOVEA.L	0(A0,D0.W),A3		;command data of page D5 | OPTM
		ADDA.L	D2,A3
		MOVEQ	#2,D6			;track advance (bytes) | OPTM
	ELSE
		MOVE.W	mmd_pblock(A2),D0
		BSR.W	GetBlockAddr
		MOVE.W	D5,D1
		MOVE.W	mmd_pline(A2),D2
		BSR.W	GetCmdPointer
		MOVEA.L	A0,A3
	ENDC
		.pf_pgdone:
		CMP.W	#FXCACHE_PAGES,D5
		BHS.S	.pf_nofill		;no room: DoFX recomputes it | OPTM
		MOVE.W	D5,D0
		ADD.W	D0,D0
		ADD.W	D0,D0
		LEA	fxcache_ptr-DB(A6),A0
		MOVE.L	A3,0(A0,D0.W)		;cmd pointer of extra page | OPTM
		MOVE.W	D5,fxcache_top-DB(A6)
		.pf_nofill:
	IFNE OPT_PFXM
		OPT_PFXF	0,0,0
		OPT_PFXF	1,2,0
		OPT_PFXF	2,4,0
		OPT_PFXF	3,6,0
	ELSE
		OPT_PREFXF	0,0
		OPT_PREFXF	1,2
		OPT_PREFXF	2,4
		OPT_PREFXF	3,6
	ENDC
		ADDQ.W	#1,D5
		CMP.W	numpages-DB(A6),D5
		BLS.W	.pf_pageloop
		RTS
		.pf_orig:
	ENDC
	; -------- PRE-FX COMMAND HANDLING LOOP ----------------------------------
		MOVEQ	#0,D5			;commAND page count
		.plr_loop1:
	IFNE OPTM_CACHE_ROW_PTRS
		TST.W	D5
		BNE.S	.plr_origptr		;pages >= 1: original | OPTM
		MOVEA.L	rowptr-DB(A6),A3		;row from _IntHandler | OPTM
	IFNE PLAYMMD0
		CMP.B	#'1',3(A2)
		BLT.S	.plr_rowmmd0
	ENDC
		ADDQ.L	#2,A3			;MMD1/2: cmd = note+2 | OPTM
		MOVEQ	#4,D6
	IFNE PLAYMMD0
		BRA.S	.plr_rowfill
		.plr_rowmmd0:
		ADDQ.L	#1,A3			;MMD0: cmd = note+1 | OPTM
		MOVEQ	#3,D6
		.plr_rowfill:
	ENDC
		MOVE.L	mmd_pblock(A2),fxcache_key-DB(A6) ;fill DoFX cache | OPTM
		MOVE.L	A3,fxcache_ptr-DB(A6)
		MOVE.W	D6,fxcache_adv-DB(A6)
		CLR.W	fxcache_top-DB(A6)		;only page 0 valid so far | OPTM
		BRA.S	.plr_ptrdone
		.plr_origptr:
	ENDC
	IFNE OPTM_ROW_CURSOR
	; -------- OPTM: extra page D5 from the page table of this block (kept by
	; StoreBlockDims) and the row offset of rowptr: no GetBlockAddr, no MULU.
	IFEQ OPTM_CACHE_ROW_PTRS
		TST.W	D5
		BEQ.S	.plr_pgorig		;page 0: original code | OPTM
	ENDC
		MOVE.L	rowptr-DB(A6),D2
		SUB.L	dims_blk-DB(A6),D2
		SUBQ.L	#8,D2			;line * numtracks * 4 | OPTM
		LSR.L	#1,D2			;line * numtracks * 2 | OPTM
		MOVEA.L	pagetbl-DB(A6),A0
		MOVE.W	D5,D0
		ADD.W	D0,D0
		ADD.W	D0,D0
		MOVEA.L	0(A0,D0.W),A3		;command data of page D5 | OPTM
		ADDA.L	D2,A3
		MOVEQ	#2,D6			;track advance (bytes) | OPTM
	IFEQ OPTM_CACHE_ROW_PTRS
		BRA.S	.plr_pgdone
		.plr_pgorig:
	ENDC
	ENDC
	IFEQ OPTM_ROW_CURSOR*OPTM_CACHE_ROW_PTRS
		MOVE.W	mmd_pblock(A2),D0
		BSR.W	GetBlockAddr
		MOVE.W	D5,D1
		MOVE.W	mmd_pline(A2),D2
		BSR.W	GetCmdPointer
		MOVEA.L	A0,A3
	ENDC
	IFNE OPTM_ROW_CURSOR
		.plr_pgdone:
	ENDC
	IFNE OPTM_CACHE_ROW_PTRS
		CMP.W	#FXCACHE_PAGES,D5
		BHS.S	.plr_ptrdone		;no room: DoFX recomputes it | OPTM
		MOVE.W	D5,D0
		ADD.W	D0,D0
		ADD.W	D0,D0
		LEA	fxcache_ptr-DB(A6),A0
		MOVE.L	A3,0(A0,D0.W)		;cmd pointer of extra page | OPTM
		MOVE.W	D5,fxcache_top-DB(A6)
		.plr_ptrdone:
	ENDC
	IFNE OPTM_UNROLL_TRACKS
		CMP.W	#4,playtracks-DB(A6)	;unrolled code is for 4 tracks only | OPTM
		BNE.W	.plr_pfxloop
		OPT_PREFXTRK	0			;unrolled | OPTM
		OPT_PREFXTRK	1
		OPT_PREFXTRK	2
		OPT_PREFXTRK	3
		ADDQ.W	#1,D5
		CMP.W	numpages-DB(A6),D5
		BLS.W	.plr_loop1		;longer loop body | OPTM
		RTS
		.plr_pfxloop:
	ENDC
		MOVEQ	#0,D7			;cLEAr track count
		LEA	trackdataptrs-DB(A6),A1
		.plr_loop1_1:
		MOVEA.L	(A1)+,A5
		CLR.B	trk_fxtype(A5)
	IFNE SKIP_TO_NEXT
		BTST	#6,$BFE001		;IF LMB		| KONEY
		BNE.S	.noskip
		MOVEQ	#$0F,D0			;MOCK A F00 CMD	| KONEY
		MOVEQ	#0,D4			;TO SKIP TO NEXT	| KONEY
		BRA.S	.doprefx_mmD0maskd	;BLOCK IN SEQ	| KONEY
		.noskip:
	ENDC
		MOVE.B	(A3),D0			;commAND #
		BEQ.S	.plr_loop1_end
		MOVEQ	#0,D4
		MOVE.B	1(A3),D4			;data byte
	IFNE PLAYMMD0
		CMP.B	#3,D6			;if adv == 3 -> MMD0
		BNE.S	.doprefx_mmD12mask
		AND.W	#$0F,D0
		BRA.S	.doprefx_mmD0maskd
		.doprefx_mmD12mask:
	ENDC
		AND.W	#$1F,D0
		.doprefx_mmD0maskd:
		BSR.S	DoPreFX
	IFEQ OPTM_PREFX_FAST
		OR.B	D0,trk_fxtype(A5)
	ENDC
		.plr_loop1_end:
		ADDA.W	D6,A3			;next track...
		ADDQ.W	#1,D7
		CMP.W	playtracks-DB(A6),D7
		BLT.S	.plr_loop1_1
		ADDQ.W	#1,D5
		CMP.W	numpages-DB(A6),D5
		BLS.W	.plr_loop1
		RTS

; *******************************************************************
; DoPreFX: Perform effects that must be handled before note playing
; *******************************************************************
; args:		A6 = DB		D0 = command number (w)
;		A5 = track data	D5 = note number
;		A4 = song		D4 = data
;				D7 = track #
; returns:	D0 = 0: play -	D0 = 1: don't play
; (OPTM_PREFX_FAST: nothing returned, "don't play" sets trk_fxtype itself)
rtplay:		MACRO
	IFEQ OPTM_PREFX_FAST
		MOVEQ	#0,D0
	ENDC
		RTS
		ENDM
rtnoplay:		MACRO
	IFEQ OPTM_PREFX_FAST
		MOVEQ	#1,D0
	ELSE
		OR.B	#1,trk_fxtype(A5)		;was OR.B D0 in the caller | OPTM
	ENDC
		RTS
		ENDM
DoPreFX:
		ADD.B	D0,D0			;* 2
		MOVE.W	.f_table(PC,D0.W),D0
		JMP	.fst(PC,D0.W)
		.f_table:	
		DC.W	.fx-.fst,.fx-.fst,.fx-.fst,.f_03-.fst,.fx-.fst,.fx-.fst,.fx-.fst,.fx-.fst
		DC.W	.f_08-.fst,.f_09-.fst,.fx-.fst,.f_0b-.fst,.f_0c-.fst,.fx-.fst,.f_0e-.fst,.f_0f-.fst
		DC.W	.fx-.fst,.fx-.fst,.fx-.fst,.fx-.fst,.fx-.fst,.f_15-.fst,.f_16-.fst,.fx-.fst
		DC.W	.fx-.fst,.f_19-.fst,.fx-.fst,.fx-.fst,.f_1c-.fst,.f_1d-.fst,.f_1e-.fst,.f_1f-.fst
		.fst:
	; ---------------- tempo (F)
		.f_0f:
		TST.B	D4			;test effect qual..
		BEQ	.fx0fchgblck		;if effect qualifier (last 2 #'s)..
		CMP.B	#$f0,D4			;..is zero, go to next block
		BHI.S	.fx0fSPecial		;if it's F1-FF something SPecial
	; ---------------- just an ordinary "change tempo"-request
	IFNE CIAB
		MOVEQ	#0,D0			;will happen!!!
		MOVE.B	D4,D0
		BSR	_SetTempo			;change The Tempo
	ENDC
		.fx:	rtplay
	; ---------------- no, it was FFx, something SPecial will happen!!
		.fx0fSPecial:
		CMP.B	#$f2,D4
		BEQ.S	.f_1f
		CMP.B	#$f4,D4
		BEQ.S	.f_1f
		CMP.B	#$f5,D4
		BNE.S	.isfxfe
	; ---------------- FF2 (or 1Fxx)
		.f_1f:
	IFNE HOLD
		MOVE.B	trk_inithold(A5),trk_noteoffcnt(A5) ;initialize hold
		BNE.S	.f_1fRTS			;not 0 -> OK
		ST	trk_noteoffcnt(A5)		;0 -> hold = 0xff (-1)
	ENDC
		.f_1fRTS:	rtnoplay
		.isfxfe:
		CMP.B	#$fe,D4
		BNE.S	.notcmdfe
	; ---------------- it was FFE, stop playing
		CLR.W	mmd_pstate(A2)
	IFNE CIAB
		MOVEA.L	craddr-DB(A6),A0
		BCLR	#0,(A0)
	ENDC
		BSR.W	SoundOff
	IFNE OPT_FXROWOK
		ST	dofx_dirty-DB(A6)		;row ends here, no DoFX: recheck | OPTM
	ENDC
		ADDA.W	#8,SP			;2 SUBroutine levels
		BRA.W	_IntHandler\.plr_exit
		.f_ffe_no8: rtplay
		.notcmdfe:
		CMP.B	#$fd,D4			;change period
		BNE.S	.isfxff
	; ---------------- FFD, change the period, don't replay the note
	IFNE TRKCHK
		CMP.W	#4,D7			;no tracks above 4, thank you!!
		BGE.S	.f_ff_RTS
	ENDC
		MOVE.L	trk_periodtbl(A5),D1	;period table
		BEQ.S	.f_1fRTS
		MOVEA.L	D1,A0
		MOVE.B	trk_currnote(A5),D0
		SUBQ.B	#1,D0			;SUB 1 to make "real" note number
	IFNE CHECK
		BMI.S	.f_1fRTS
	ENDC
		ADD.B	msng_playtransp(A4),D0
		ADD.B	trk_stransp(A5),D0
		ADD.W	D0,D0
		BMI.S	.f_1fRTS
		MOVE.W	0(A0,D0.W),trk_prevper(A5)	;get & push the period
		rtnoplay
		.isfxff:
		CMP.B	#$ff,D4			;note off??
		BNE.S	.f_ff_RTS
		MOVE.W	D7,D0
	IFNE SYNTH*OPTM_DMA_WAIT
	IFGT MAX_NUMTRACKS-4
		CMP.W	#4,D7			;tracks 4..: 22 byte struct, no synth | FIX
		BCC.S	.f_ff_co
	ENDC
		TST.L	trk_synthptr(A5)	;a synth plays? | FIX
		BNE.S	.f_ff_syn		; | FIX
		.f_ff_co:
	ENDC
		MOVE.L	A1,-(SP)
		BSR.W	_ChannelOff
		MOVE.L	(SP)+,A1
		.f_ff_RTS: rtplay
	IFNE SYNTH*OPTM_DMA_WAIT
	; -------- FIX: FFF stops a synth, Paula ends it at trk_newper (the period
	; it last pushed). A note in this row stops it again, but that stop
	; records trk_prevper only (_ChannelOff cleared trk_synthptr), so
	; _StartDMA waited for a shorter old period (lost note). Record the synth
	; period here as OPT_OFFPER does, after the stop (FASTEND: 124). | FIX
		.f_ff_syn:
		TST.B	trk_currnote(A5)	;no note in this row: no restart | FIX
		BEQ.S	.f_ff_co		; | FIX
		MOVE.W	trk_newper(A5),D1	; | FIX
		CMP.W	trk_prevper(A5),D1	; | FIX
		BLS.S	.f_ff_co		;the stop of the note records enough | FIX
		MOVE.L	A1,-(SP)		; | FIX
		MOVE.W	D1,-(SP)		; | FIX
		BSR.W	_ChannelOff		; | FIX
		MOVE.W	(SP)+,D1		;old period of the synth | FIX
		CMP.W	DMAoffper-DB(A6),D1	; | FIX
		BLS.S	.f_ff_x			; | FIX
	IFNE OPTM_DMA_FASTEND
		CMP.W	#448,D1			; | FIX
		BHI.S	.f_ff_big		;low note: end its word fast | FIX
	ENDC
		MOVE.W	D1,DMAoffper-DB(A6)	;longest so far | FIX
	IFNE OPTM_DMA_FASTEND
		BRA.S	.f_ff_x			; | FIX
		.f_ff_big:
		MOVE.W	#449,DMAoffper-DB(A6)	;exact wait | FIX
		MOVEA.L	trk_audioaddr(A5),A1	; | FIX
		MOVE.W	#124,ac_per(A1)		;2nd byte of its last word at 124 | FIX
		MOVE.L	$dff004,DMAfepos-DB(A6)	;beam after the write | FIX
		CMP.W	DMAoffbig-DB(A6),D1	; | FIX
		BLS.S	.f_ff_x			; | FIX
		MOVE.W	D1,DMAoffbig-DB(A6)	;longest fast-ended period | FIX
	ENDC
		.f_ff_x:
		MOVE.L	(SP)+,A1		; | FIX
		BRA.S	.f_ff_RTS		; | FIX
	ENDC
	; ---------------- F00, called Pattern Break in ST
		.fx0fchgblck:
		MOVE.B	#1,nextblock-DB(A6)		;next block????...YES!!!! (F00)
		BRA.S	.f_ff_RTS
	; ---------------- was not Fxx, then it's something else!!
		.f_0e:
	IFNE SYNTH	; NO E00 CMD IF SYNTH DISABLED	| KONEY
	IFNE CHECK
		CMP.B	#4,D7
		BGE.S	.f_0e_RTS
	ENDC
		BSET	#0,trk_miscflags(A5)	; THIS IS FOR SYNTHSOUNDS
		MOVE.B	D4,trk_wfcmd+1(A5)		; set waveform commAND position ptr
		.f_0e_RTS: rtplay
	ENDC		; NO E00 CMD IF SYNTH DISABLED	| KONEY
	; ---------------- change volume
		.f_0c:
		MOVE.B	D4,D0
		BPL.S	.plr_nosetdefvol
		AND.B	#$7F,D0
	IFNE CHECK
		CMP.B	#64,D0
		BGT.S	.go_nocmd
	ENDC
		MOVEQ	#0,D1
		MOVE.B	trk_previnstr(A5),D1
		ASL.W	#3,D1
		MOVE.B	D0,inst_svol(A4,D1.W)	;set new svol
		BRA.S	.plr_setvol
		.plr_nosetdefvol:
		BTST	#4,msng_flags(A4)		;look at flags
		BNE.S	.volhex
	IFEQ OPTM_PREFX_FAST
		LSR.B	#4,D0			;get number from left
		MULU	#10,D0			;number of tens
		MOVE.B	D4,D1			;get again
		AND.B	#$0f,D1			;this time don't get tens
		ADD.B	D1,D0			;ADD them
	ELSE
		LEA	dectab(PC),A0		;D4 = $00-$7F (zero extended) | OPTM
		MOVE.B	0(A0,D4.W),D0		;tens * 10 + units (byte) | OPTM
	ENDC
		.volhex:
	IFNE CHECK
		CMP.B	#64,D0
		BHI.S	.go_nocmd
	ENDC
		.plr_setvol:
		MOVE.B	D0,trk_prevvol(A5)
		.go_nocmd: rtplay
	; ---------------- tempo2 change??
		.f_09:
	IFNE CHECK
		AND.B	#$1F,D4
		BNE.S	.fx9chk
		MOVEQ	#$20,D4
	ENDC
		.fx9chk:
		MOVE.B	D4,msng_tempo2(A4)
		.f_09_RTS: rtplay
	; ---------------- block delay
		.f_1e:
		TST.W	blkdelay-DB(A6)
		BNE.S	.f_1e_RTS
		ADDQ.W	#1,D4
		MOVE.W	D4,blkdelay-DB(A6)
		.f_1e_RTS: rtplay
	; ---------------- finetune
		.f_15:
	IFNE CHECK
		CMP.B	#7,D4
		BGT.S	.f_15_RTS
		CMP.B	#-8,D4
		BLT.S	.f_15_RTS
	ENDC
		MOVE.B	D4,trk_finetune(A5)
		.f_15_RTS: rtplay
	; ---------------- repeat loop
		.f_16:
		TST.B	D4
		BNE.S	.plr_dorpt
		MOVE.W	mmd_pline(A2),rptline-DB(A6)
		BRA.S	.f_16_RTS
		.plr_dorpt:
		TST.W	rptcounter-DB(A6)
		BEQ.S	.plr_newrpt
		SUBQ.W	#1,rptcounter-DB(A6)
		BEQ.S	.f_16_RTS
		BRA.S	.plr_setrptline
		.plr_newrpt:
		MOVE.B	D4,rptcounter+1-DB(A6)
		.plr_setrptline:
		MOVE.W	rptline-DB(A6),D0
		ADDQ.W	#1,D0
		MOVE.W	D0,nextblockline-DB(A6)
		.f_16_RTS: rtplay
	; ---------------- preset change
		.f_1c:
		CMP.B	#$80,D4
		BHI.S	.f_1c_RTS
		MOVEQ	#0,D1
		MOVE.B	trk_previnstr(A5),D1
		ADD.W	D1,D1
		LEA	ext_midipsets-DB(A6),A0
		EXT.W	D4
		MOVE.W	D4,0(A0,D1.W)		;set MIDI preset
		.f_1c_RTS: rtplay
	; ---------------- note off time set??
		.f_08:
	IFNE HOLD
		MOVE.B	D4,D0
		LSR.B	#4,D4			;extract left  nibble
		AND.B	#$0f,D0			; "   "  right  "  "
		MOVE.B	D4,trk_initdecay(A5)	;left = decay
		MOVE.B	D0,trk_inithold(A5)		;right = hold
	ENDC
		rtplay
	; ---------------- sample begin offset
		.f_19:
		LSL.W	#8,D4
		MOVE.W	D4,trk_soffset(A5)
		.f_19_RTS: rtplay
	; ---------------- cmd Bxx, "position jump"
		.f_0b:
	IFNE CHECK
	IFEQ OPTM_FIXED_FORMAT
		CMP.B	#'2',3(A2)
		BEQ.S	.chk0b_mmD2
	ENDC
	IFNE OPTM_FIXED_FORMAT-2
		CMP.W	msng_songlen(A4),D4
		BHI.S	.f_0b_RTS
	ENDC
	IFEQ OPTM_FIXED_FORMAT
		BRA.S	.chk0b_end
	ENDC
	IFNE OPTM_FIXED_FORMAT-1
		.chk0b_mmD2:
		MOVE.W	mmd_pseq(A2),D0		;get seq number
		MOVEA.L	msng_pseqs(A4),A0		;ptr to playseqs
		MOVEA.L	0(A0,D0.W),A0		;A0 = ptr to curr PlaySeq
		CMP.W	40(A0),D4			;test song length
		BHI.S	.f_0b_RTS
	ENDC
		.chk0b_end:
	ENDC
		MOVE.W	D4,mmd_pseqnum(A2)
		ST	nextblock-DB(A6)		; = 1
		.f_0b_RTS: rtplay
	; ---------------- cmd 1Dxx, jump to next seq, line # SPecified
		.f_1d:
		MOVE.W	#$1ff,nextblock-DB(A6)
		ADDQ.W	#1,D4
		MOVE.W	D4,nextblockline-DB(A6)
		rtplay
	; ---------------- try portamento (3)
		.f_03:
	IFNE TRKCHK
		CMP.W	#4,D7
		BGE.S	.f_03_RTS
	ENDC
		MOVEQ	#0,D0
		MOVE.B	trk_currnote(A5),D0
		SUBQ.B	#1,D0			;SUBtract note number
		BMI.S	.plr_setfx3SPd		;0 -> set new SPeed
		MOVE.L	trk_periodtbl(A5),D1
		BEQ.S	.f_03_RTS
		MOVEA.L	D1,A0
		ADD.B	msng_playtransp(A4),D0	;play tranSPose
		ADD.B	trk_stransp(A5),D0		;AND instrument tranSPose
		BMI.S	.f_03_RTS			;again.. too low
		ADD.W	D0,D0
		MOVE.W	0(A0,D0.W),trk_porttrgper(A5)	;period of this note is the target
		.plr_setfx3SPd:
		TST.B	D4			;qual??
		BEQ.S	.f_03_RTS			;0 -> do nothing
		MOVE.B	D4,trk_prevportspd(A5)	;store SPeed
		.f_03_RTS: rtnoplay
	IFNE OPT_ROWF*OPT_PFXM
; OPTM_ROW_FAST: page 0 pre-fx is in _IntHandler, one return address less
; than through DoPreFXLoop: 0F goes through here, FFE drops 2. | OPTM
OPT_PFX2:
		BSR.W	DoPreFX
		RTS
	ENDC
	IFNE OPTM_PREFX_FAST
; decimal volume of cmd 0C: (n >> 4) * 10 + (n & 15), low byte (as the MULU
; version), n = $00-$7F | OPTM
dectab:
OPTDECV	SET	0
		REPT	128
		DC.B	(((OPTDECV>>4)*10)+(OPTDECV&15))&255
OPTDECV	SET	OPTDECV+1
		ENDR
	ENDC

; *******************************************************************
; DoFX: HANDle effects, hold/fade etc.
; *******************************************************************
	IFNE OPTM_UNROLL_TRACKS
; -------- OPTM_UNROLL_TRACKS: one track of each DoFX loop, \1 = track # --
	IFNE HOLD
OPT_HOLDTRK:	MACRO
		LEA	t03d+\1*T03SZ-DB(A6),A5	;this track's struct | OPTM
		MOVEQ	#\1,D7			;track # for HoldAndFade | OPTM
		BSR.W	HoldAndFade
		ENDM
	ENDC
OPTFXTEST	SET	1			;0: trk_fxtype known 0, no test | OPTM
OPT_FXTRK:	MACRO
	IFNE OPTM_SKIP_EMPTY_FX*(1-PLAYMMD0)
		MOVE.W	(A3),D4			;cmd+data (word aligned in MMD1/2)
		BEQ.S	.dofx_lenD2_1\@		;00 00: no-op | OPTM
	ENDC
		LEA	t03d+\1*T03SZ-DB(A6),A5	;this track's struct | OPTM
	IFNE OPTM_SKIP_EMPTY_FX*OPTFXTEST
		TST.B	trk_fxtype(A5)
		BNE.S	.dofx_lenD2_1\@		;skip | OPTM
	ENDC
		MOVEQ	#0,D4
		MOVE.B	(A3),D0			;commAND #
		MOVE.B	1(A3),D4			;data byte
	IFNE PLAYMMD0
		CMP.B	#3,D6			;if adv == 3 -> MMD0
		BNE.S	.dofx_mmD12mask\@
		AND.W	#$0F,D0
		BRA.S	.dofx_mmD0maskd\@
		.dofx_mmD12mask\@:
	ENDC
		AND.W	#$1F,D0
		.dofx_mmD0maskd\@:
	IFNE OPTM_SKIP_EMPTY_FX
		BNE.S	.dofx_chfx\@		;cmd <> 0 (Z from AND) | OPTM
		TST.B	D4
		BEQ.S	.dofx_lenD2_1\@		;00 00: no-op | OPTM
	ENDC
	IFEQ OPTM_SKIP_EMPTY_FX
	IFNE OPTFXTEST
		TST.B	trk_fxtype(A5)
		BGT.S	.dofx_lenD2_1\@		;1 = skip
		BNE.S	.dofx_lenD2_1\@
	ENDC
	ENDC
		.dofx_chfx\@:
		MOVEQ	#\1,D7			;track # for ChannelFX | OPTM
		BSR.W	ChannelFX
		.dofx_lenD2_1\@:
		ADDA.W	D6,A3			;next track...
		ENDM
OPT_UPDTRK:	MACRO
		LEA	t03d+\1*T03SZ-DB(A6),A5	;this track's struct | OPTM
	IFNE HOLD
		TST.B	trk_fxtype(A5)
		BNE.S	.dofx_lenD3\@		;only in case 0 (norm)
	ENDC
		BSR.W	UpdatePerVol		;(does not use D7) | OPTM
		.dofx_lenD3\@:
		ENDM
	ENDC

	IFNE FASTDOFX
; -------- OPTM_FAST_DOFX: DoFX for 4 tracks, \1 = track # ---------------
; Fields are read as t03d+n*T03SZ+field-DB(A6): no struct pointer needed.
	IFNE HOLD
; Hold/fade: the usual case (no hold counting, no fade) does nothing but
; CLR.B trk_fxtype, and trk_fxtype is already 0 here (see dofx_dirty), so
; only the other cases call HoldAndFade. | OPTM
OPT_HOLDF:	MACRO
	IFEQ OPT_HOLDI
		TST.B	t03d+\1*T03SZ+trk_noteoffcnt-DB(A6)	;hold counting? | OPTM
		BPL.S	.hf_call\@
		TST.B	t03d+\1*T03SZ+trk_fadespd-DB(A6)	;fading? | OPTM
		BEQ.S	.hf_done\@		;neither: nothing to do | OPTM
		.hf_call\@:
		LEA	t03d+\1*T03SZ-DB(A6),A5
		MOVEQ	#\1,D7
		BSR.W	HoldAndFade
		.hf_done\@:
	ELSE
	; -------- OPTM_HOLD_INLINE: the hold countdown inline, HoldAndFade only called for
	; the end of a hold (its decay part) or a fade (its fade part) | OPTM
		TST.B	t03d+\1*T03SZ+trk_noteoffcnt-DB(A6)	;hold counting? | OPTM
		BPL.S	.hf_cnt\@			; | OPTM
		TST.B	t03d+\1*T03SZ+trk_fadespd-DB(A6)	;fading? | OPTM
		BEQ.S	.hf_done\@		;neither: nothing to do | OPTM
	IFNE OPT_HMASK*OPTHMREC
		BSET	#\1,D4			;fades: test it on the effect ticks | OPTM
	ENDC
		.hf_fade\@:
		LEA	t03d+\1*T03SZ-DB(A6),A5			; | OPTM
		BSR.W	OPT_HAFADE		;fade only | OPTM
		BRA.S	.hf_done\@			; | OPTM
		.hf_cnt\@:
	IFNE OPT_HMASK*OPTHMREC
		BSET	#\1,D4			;holds: test it on the effect ticks | OPTM
	ENDC
		SUBQ.B	#1,t03d+\1*T03SZ+trk_noteoffcnt-DB(A6)	;as HoldAndFade | OPTM
		BMI.S	.hf_end\@			;hold ends now | OPTM
		TST.B	t03d+\1*T03SZ+trk_fadespd-DB(A6)	;fading? | OPTM
		BNE.S	.hf_fade\@			; | OPTM
		BRA.S	.hf_done\@			; | OPTM
		.hf_end\@:
		LEA	t03d+\1*T03SZ-DB(A6),A5			; | OPTM
		MOVEQ	#\1,D7			; | OPTM
		BSR.W	OPT_HAFEND		;decay, then fade | OPTM
		.hf_done\@:
	ENDC
		ENDM
	ENDC
; UpdatePerVol inlined. In: D6 = -1, D7 = 0, A3 = $dff0a0. Same register
; writes in the same order (synth wave ptr/len, period, volume). | OPTM
OPT_UPDF:	MACRO
		MOVE.W	t03d+\1*T03SZ+trk_prevper-DB(A6),D5
	IFNE SYNTH
		MOVE.L	t03d+\1*T03SZ+trk_synthptr-DB(A6),D0	;D0 = 0 if no synth | OPTM
		BEQ.S	.uf_per\@
		LEA	t03d+\1*T03SZ-DB(A6),A5
		BSR.W	synth_startD5		;D5 = period (keeps A3, D6, D7) | OPTM
	IFEQ OPT_STVOL
		MOVEQ	#0,D0			;volume index must be a word | OPTM
	ELSE
	; -------- OPTM_SYNTH_TVOL: the synth handler has just stored trk_tempvol and left
	; it in D4.B: no reload and compare. Same writes (period, then volume). | OPTM
		MOVE.B	D6,t03d+\1*T03SZ+trk_tempvol-DB(A6)	;ST tempvol (as below) | OPTM
		MOVE.L	t03d+\1*T03SZ+trk_vibrAdjust-DB(A6),D1	;vibr:arp adjusts | OPTM
		BEQ.S	.uf_snoadj\@			; | OPTM
		MOVE.L	D7,t03d+\1*T03SZ+trk_vibrAdjust-DB(A6)	;CLR both adjusts | OPTM
		SUB.W	D1,D5			;- arpadjust | OPTM
		SWAP	D1			; | OPTM
		ADD.W	D1,D5			;+ vibrAdjust | OPTM
		.uf_snoadj\@:
		MOVE.W	D5,\1*16+ac_per(A3)	;push period | OPTM
		MOVEQ	#0,D0			;volume index must be a word | OPTM
		MOVE.B	D4,D0			;tempvol (synth volume) | OPTM
		BPL.S	.uf_vol\@		;0-127 | OPTM
		BRA.S	.uf_tneg\@		;128-255: prevvol, as below | OPTM
	ENDC
	ENDC
	IFEQ SYNTH
	IFNE RELVOL
		MOVEQ	#0,D0			;volume index must be a word | OPTM
	ENDC
	ENDC
		.uf_per\@:
		MOVE.L	t03d+\1*T03SZ+trk_vibrAdjust-DB(A6),D1	;vibr:arp adjusts | OPTM
		BEQ.S	.uf_noadj\@		;both 0: nothing to add or clear | OPTM
		MOVE.L	D7,t03d+\1*T03SZ+trk_vibrAdjust-DB(A6)	;CLR both adjusts | OPTM
		SUB.W	D1,D5			;- arpadjust | OPTM
		SWAP	D1
		ADD.W	D1,D5			;+ vibrAdjust | OPTM
		.uf_noadj\@:
		MOVE.W	D5,\1*16+ac_per(A3)	;push period | OPTM
		CMP.B	t03d+\1*T03SZ+trk_tempvol-DB(A6),D6
		BEQ.S	.uf_prevvol\@		;tempvol = $FF (usual): keep it | OPTM
		MOVE.B	t03d+\1*T03SZ+trk_tempvol-DB(A6),D0
		MOVE.B	D6,t03d+\1*T03SZ+trk_tempvol-DB(A6)	;ST tempvol | OPTM
		TST.B	D0
		BPL.S	.uf_vol\@		;tempvol 0-127 | OPTM
	IFNE RELVOL*OPTM_VOL_TABLE
	IFNE OPT_STVOL
		.uf_tneg\@:
	ENDC
		MOVE.B	t03d+\1*T03SZ+trk_prevvol-DB(A6),D0
		BPL.S	.uf_vol\@		;0-127: in the table | OPTM
		.uf_big\@:
		MULU	t03d+\1*T03SZ+trk_trackvol-DB(A6),D0	;128-255: as before | OPTM
		LSR.W	#8,D0
		MOVE.B	D0,\1*16+ac_vol+1(A3)
		BRA.S	.uf_end\@
		.uf_prevvol\@:
		MOVE.B	t03d+\1*T03SZ+trk_prevvol-DB(A6),D0
		BMI.S	.uf_big\@
		.uf_vol\@:
		LEA	voltab+\1*128-DB(A6),A0	;(v * trackvol) >> 8 | OPTM
		MOVE.B	0(A0,D0.W),\1*16+ac_vol+1(A3)
		.uf_end\@:
	ELSE
		.uf_prevvol\@:
	IFNE OPT_STVOL
		.uf_tneg\@:
	ENDC
		MOVE.B	t03d+\1*T03SZ+trk_prevvol-DB(A6),D0
		.uf_vol\@:
	IFNE RELVOL
		MULU	t03d+\1*T03SZ+trk_trackvol-DB(A6),D0
		LSR.W	#8,D0
	ENDC
		MOVE.B	D0,\1*16+ac_vol+1(A3)	;push volume | OPTM
	ENDC
		ENDM
	ENDC

	IFNE OPT_UPVF
; -------- OPTM_UPV_FAST (RELVOL=0): OPT_UPDF with the usual case (no synth,
; both adjusts 0, tempvol = $FF) as two memory to memory moves; the other
; cases are jumped over. Same register writes in the same order, same
; memory. In: D6 = -1, D7 = 0, A3 = $dff0a0. | OPTM
OPT_UPDV:	MACRO
	IFNE SYNTH
		MOVE.L	t03d+\1*T03SZ+trk_synthptr-DB(A6),D0	;D0 = 0 if no synth | OPTM
		BEQ.S	.uv_nosyn\@
		MOVE.W	t03d+\1*T03SZ+trk_prevper-DB(A6),D5
		LEA	t03d+\1*T03SZ-DB(A6),A5
		BSR.W	synth_startD5		;D5 = period (keeps A3, D6, D7) | OPTM
		MOVE.L	t03d+\1*T03SZ+trk_vibrAdjust-DB(A6),D1	;vibr:arp adjusts | OPTM
		BEQ.S	.uv_perD5\@
		BRA.S	.uv_adjD5\@
		.uv_nosyn\@:
	ENDC
		MOVE.L	t03d+\1*T03SZ+trk_vibrAdjust-DB(A6),D1	;vibr:arp adjusts | OPTM
		BEQ.S	.uv_noadj\@		;both 0 (usual) | OPTM
		MOVE.W	t03d+\1*T03SZ+trk_prevper-DB(A6),D5
		.uv_adjD5\@:
		MOVE.L	D7,t03d+\1*T03SZ+trk_vibrAdjust-DB(A6)	;CLR both adjusts | OPTM
		SUB.W	D1,D5			;- arpadjust | OPTM
		SWAP	D1
		ADD.W	D1,D5			;+ vibrAdjust | OPTM
	IFNE SYNTH
		.uv_perD5\@:
	ENDC
		MOVE.W	D5,\1*16+ac_per(A3)	;push period | OPTM
		BRA.S	.uv_vol\@
		.uv_noadj\@:
		MOVE.W	t03d+\1*T03SZ+trk_prevper-DB(A6),\1*16+ac_per(A3)	;push period | OPTM
		.uv_vol\@:
		CMP.B	t03d+\1*T03SZ+trk_tempvol-DB(A6),D6
		BEQ.S	.uv_prevvol\@		;tempvol = $FF (usual): keep it | OPTM
		MOVE.B	t03d+\1*T03SZ+trk_tempvol-DB(A6),D0
		MOVE.B	D6,t03d+\1*T03SZ+trk_tempvol-DB(A6)	;ST tempvol | OPTM
		TST.B	D0
		BMI.S	.uv_prevvol\@		;tempvol 128-254: prevvol | OPTM
		MOVE.B	D0,\1*16+ac_vol+1(A3)	;push volume (tempvol 0-127) | OPTM
		BRA.S	.uv_end\@
		.uv_prevvol\@:
		MOVE.B	t03d+\1*T03SZ+trk_prevvol-DB(A6),\1*16+ac_vol+1(A3)	;push volume | OPTM
		.uv_end\@:
		ENDM
	ENDC

	IFNE OPT_FXDEAD
; -------- OPTM_FX_SKIPDEAD: commands ChannelFX only returns for -----------
; Bit n set = command n does nothing in ChannelFX on this tick (its jump
; table entry is .fx_xx/.fx_10 = RTS, or .fx_0c, or it tests the counter /
; FLAG_STSLIDE first and returns). 13 is not in the masks (counter < 3),
; nor 18 (counter = data), 0F and 1F (data). | OPTM
FXD_ALL	EQU	(1<<$08)|(1<<$09)|(1<<$0B)|(1<<$0C)|(1<<$0E)|(1<<$10)|(1<<$15)|(1<<$16)|(1<<$17)|(1<<$19)|(1<<$1C)|(1<<$1D)|(1<<$1E)
FXD_CNT	EQU	FXD_ALL|(1<<$11)|(1<<$12)|(1<<$1A)|(1<<$1B)	;counter > 0: tick 0 only commands | OPTM
FXD_SL0	EQU	FXD_ALL|(1<<$01)|(1<<$02)|(1<<$03)|(1<<$05)|(1<<$06)|(1<<$0A)|(1<<$0D)	;tick 0, FLAG_STSLIDE | OPTM
; One track of the DoFX fast path, \1 = track #. D2 = mask (A1 = copy),
; D6 = track advance, MMD1/2 only (word aligned cmd+data). Same calls of
; ChannelFX as OPT_FXTRK minus the ones that would just return. D4 = data
; byte as a word (ChannelFX only uses D4.B/D4.W). | OPTM
OPT_FXTRKD:	MACRO
		MOVE.W	(A3),D4			;cmd+data | OPTM
		BEQ.S	.fd_next\@		;00 00: no-op | OPTM
		MOVEQ	#$1F,D0
		AND.B	(A3),D0			;command # | OPTM
		BTST	D0,D2			;nothing to do on this tick? | OPTM
		BNE.S	.fd_next\@		;then no ChannelFX call | OPTM
		LEA	t03d+\1*T03SZ-DB(A6),A5	;this track's struct | OPTM
	IFNE OPTFXTEST
		TST.B	trk_fxtype(A5)
		BNE.S	.fd_next\@		;skip | OPTM
	ENDC
		AND.W	#$00FF,D4			;data byte | OPTM
		MOVEQ	#\1,D7			;track # for ChannelFX | OPTM
	IFNE OPT_FXLIVE
		BSET	D5,fxlive-DB(A6)		;page D5 has work after tick 0 | OPTM
	ENDC
		BSR.W	ChannelFX
		MOVE.L	A1,D2			;mask again (0F/1F: _PlayNote uses D2) | OPTM
		.fd_next\@:
		ADDA.W	D6,A3			;next track... | OPTM
		ENDM
	ENDC

	IFNE OPT_FXLIVE
; -------- OPTM_FX_LIVE: one track of a page with work on an effect tick,
; \1 = track #, \2 = offset of its command (A3 = track 0 command of the
; page): as OPT_FXTRKD without pointer steps. D2 = mask (FXD_CNT): no 0F/1F
; in such a row (fx_0f/.fx_1f set fxlive to $FF), so ChannelFX keeps D2. | OPTM
OPT_FXTRKL:	MACRO
		MOVE.W	\2(A3),D4			;cmd+data | OPTM
		BEQ.S	.fl_next\@		;00 00: no-op | OPTM
		MOVEQ	#$1F,D0			; | OPTM
		AND.B	\2(A3),D0			;command # | OPTM
		BTST	D0,D2			;nothing to do on this tick? | OPTM
		BNE.S	.fl_next\@		;then no ChannelFX call | OPTM
		LEA	t03d+\1*T03SZ-DB(A6),A5	;this track's struct | OPTM
	IFEQ HOLD
		TST.B	trk_fxtype(A5)			; | OPTM
		BNE.S	.fl_next\@		;skip | OPTM
	ENDC
		AND.W	#$00FF,D4			;data byte | OPTM
		MOVEQ	#\1,D7			;track # for ChannelFX | OPTM
		BSR.W	ChannelFX			; | OPTM
		.fl_next\@:
		ENDM
	ENDC

DoFX:
		MOVEQ	#0,D3
		MOVE.B	mmd_counter(A2),D3
	IFNE FASTDOFX
		.dofx_cnt:			;entry with D3 = counter (fx ticks) | OPTM
	IFNE OPT_FXLIVE
	; -------- OPTM_FX_LIVE: the row tick's scan (or the first one after
	; _PlayModule) sets bit n of fxlive for each ChannelFX call on page n:
	; the same row has commands with work after tick 0 only on those pages
	; (FXD_ALL is a part of FXD_CNT, trk_fxtype and the cache do not change
	; within a row, dofx_dirty is set again by the next row). $FF = not
	; known per page (0F/1F can play a note, which changes D5; page not
	; cached): all pages as before. $FE: FLAG_STSLIDE row (tick 0 skipped
	; the slides): the first fx tick scans all pages and sets fxlive. | OPTM
		TST.B	dofx_dirty-DB(A6)			; | OPTM
		BEQ.S	.dofx_lfx		;effect tick: fast path valid | OPTM
		BRA.W	.dofx_check		;(keeps the flags) mask picked there | OPTM
		.dofx_lfx:
		TST.B	D3			; | OPTM
		BEQ.W	.dofx_lmask		;counter 0 without a row (block delay) | OPTM
	IFNE HOLD
	IFEQ OPT_HMASK
		OPT_HOLDF	0			; | OPTM
		OPT_HOLDF	1			; | OPTM
		OPT_HOLDF	2			; | OPTM
		OPT_HOLDF	3			; | OPTM
	ELSE
	; -------- OPTM_HOLD_IDLE: only the tracks that held or faded at the last
	; full test (bit n of hfmask). A track starts to hold only with a note:
	; on the row tick before DoFX (full test there) or by .playfxnote,
	; which sets all bits. HoldAndFade keeps D4. | OPTM
		MOVE.B	hfmask-DB(A6),D4		;tracks to test | OPTM
		BEQ.W	.dofx_hmd			;none (usual) | OPTM
		LSR.B	#1,D4			; | OPTM
		BCC.S	.dofx_hm1			; | OPTM
		OPT_HOLDF	0			; | OPTM
		.dofx_hm1:
		LSR.B	#1,D4			; | OPTM
		BCC.S	.dofx_hm2			; | OPTM
		OPT_HOLDF	1			; | OPTM
		.dofx_hm2:
		LSR.B	#1,D4			; | OPTM
		BCC.S	.dofx_hm3			; | OPTM
		OPT_HOLDF	2			; | OPTM
		.dofx_hm3:
		LSR.B	#1,D4			; | OPTM
		BCC.S	.dofx_hmd			; | OPTM
		OPT_HOLDF	3			; | OPTM
		.dofx_hmd:
	ENDC
	ENDC
		MOVE.B	fxlive-DB(A6),D5		;command pages with work in this row | OPTM
		BEQ.W	.dofx_upd		;none: nothing to read | OPTM
		MOVEA.L	#FXD_CNT,A1		;(MOVEA keeps the flags) | OPTM
		BMI.W	.dofx_lneg		;$FF: all pages, as before ($FE: see there) | OPTM
		MOVE.L	A1,D2			;commands that do nothing now | OPTM
		LSR.B	#1,D5			; | OPTM
	IFNE HOLD
		BCC.S	.dofx_lx			;page 0: nothing to do | OPTM
	ELSE
		BCC.W	.dofx_lx			;(HOLD=0: longer page code) | OPTM
	ENDC
		MOVEA.L	fxcache_ptr-DB(A6),A3	;page 0 (cached) | OPTM
		OPT_FXTRKL	0,0			; | OPTM
		OPT_FXTRKL	1,4			; | OPTM
		OPT_FXTRKL	2,8			; | OPTM
		OPT_FXTRKL	3,12			; | OPTM
		.dofx_lx:
		TST.B	D5			; | OPTM
		BEQ.W	.dofx_upd		;no extra page with work | OPTM
		LEA	fxcache_ptr+4-DB(A6),A1	;extra pages 1-3 (cached, see .dofx_fnocache) | OPTM
		.dofx_lxp:
		LSR.B	#1,D5			; | OPTM
	IFNE HOLD
		BCC.S	.dofx_lxn			; | OPTM
	ELSE
		BCC.W	.dofx_lxn			; | OPTM
	ENDC
		MOVEA.L	(A1),A3			;extra page: 2 bytes/track | OPTM
		OPT_FXTRKL	0,0			; | OPTM
		OPT_FXTRKL	1,2			; | OPTM
		OPT_FXTRKL	2,4			; | OPTM
		OPT_FXTRKL	3,6			; | OPTM
		.dofx_lxn:
		ADDQ.L	#4,A1			; | OPTM
		TST.B	D5			; | OPTM
	IFNE HOLD
		BNE.S	.dofx_lxp			; | OPTM
	ELSE
		BNE.W	.dofx_lxp			; | OPTM
	ENDC
		BRA.W	.dofx_upd			; | OPTM
		.dofx_lneg:			;fxlive negative: all pages | OPTM
		CMP.B	#$FE,D5			;FLAG_STSLIDE row: tick 0 skipped the slides | OPTM
		BNE.W	.dofx_scan		;$FF: every tick | OPTM
		CLR.B	fxlive-DB(A6)		;first fx tick: this scan sets the pages | OPTM
		BRA.W	.dofx_scan			; | OPTM
		.dofx_lmask:
	ENDC
	; -------- OPTM_FAST_DOFX: 4 tracks with page 0 cached (the usual case) --
	; Same work and register writes as the loops below, but: hold/fade is
	; tested inline, UpdatePerVol is inlined and the trk_fxtype tests are
	; dropped (HOLD=1: loop 1 leaves them all 0). Its conditions (4 tracks,
	; cache key = fxplineblk, all trk_fxtype 0) are checked only when
	; dofx_dirty is set: before DoPreFXLoop and by _PlayModule, the only
	; places (with DoFX's own loops below) that can change them. | OPTM
	IFNE OPT_FXDEAD
		MOVEA.L	#FXD_CNT,A1		;commands that do nothing now (A1 is | OPTM
		TST.B	D3			;kept by ChannelFX/_PlayNote) | OPTM
		BNE.S	.dofx_mask
		MOVEA.L	#FXD_ALL,A1		;first tick of the row | OPTM
		BTST	#5,msng_flags(A4)	;FLAG_STSLIDE: no slides on tick 0 | OPTM
		BEQ.S	.dofx_mask
		MOVEA.L	#FXD_SL0,A1
		.dofx_mask:
	ENDC
		TST.B	dofx_dirty-DB(A6)
		BNE.W	.dofx_check		;row tick: check the conditions | OPTM
		.dofx_fast:
	IFNE HOLD
	IFNE OPT_HMASK
		MOVEQ	#0,D4			;hfmask of this test (OPTM_HOLD_IDLE) | OPTM
OPTHMREC	SET	1			; | OPTM
	ENDC
		OPT_HOLDF	0
		OPT_HOLDF	1
		OPT_HOLDF	2
		OPT_HOLDF	3
	IFNE OPT_HMASK
OPTHMREC	SET	0			; | OPTM
		MOVE.B	D4,hfmask-DB(A6)		;tracks for the effect ticks | OPTM
	ENDC
	ENDC
	IFNE OPT_FXLIVE
		.dofx_scan:			;(OPTM_FX_LIVE: all pages) | OPTM
	ENDC
		MOVEQ	#0,D5			;page 0 (cached) | OPTM
		MOVEA.L	fxcache_ptr-DB(A6),A3
	IFNE PLAYMMD0
		MOVE.W	fxcache_adv-DB(A6),D6
	ELSE
		MOVEQ	#4,D6			;page 0 of MMD1/2: 4 bytes/track | OPTM
	ENDC
		.dofx_ftrk:
	IFNE OPT_FXDEAD
		MOVE.L	A1,D2			;mask of this tick (GetCmdPointer uses D2) | OPTM
OPTFXTEST	SET	1-HOLD			;HOLD=1: trk_fxtype is 0 | OPTM
		OPT_FXTRKD	0
		OPT_FXTRKD	1
		OPT_FXTRKD	2
		OPT_FXTRKD	3
OPTFXTEST	SET	1
	ELSE
OPTFXTEST	SET	1-HOLD			;HOLD=1: trk_fxtype is 0 | OPTM
		OPT_FXTRK	0
		OPT_FXTRK	1
		OPT_FXTRK	2
		OPT_FXTRK	3
OPTFXTEST	SET	1
	ENDC
		ADDQ.W	#1,D5
		CMP.W	numpages-DB(A6),D5
		BLS.W	.dofx_fpage		;more pages | OPTM
	; UpdatePerVol for the 4 tracks, inlined | OPTM
	IFNE OPT_FXLIVE
		.dofx_upd:
	ENDC
		MOVEQ	#0,D7			;for CLR.L trk_vibrAdjust | OPTM
		MOVEQ	#-1,D6			;for ST trk_tempvol | OPTM
		LEA	$dff0a0,A3		;trk_audioaddr of track 0 | OPTM
	IFNE OPT_OLDPER
	; OPTM_DMA_OLDPER: a channel was stopped in this tick: stamp the beam
	; before the period writes below (all of them come after this read),
	; for _StartDMA. Valid if the high byte of DMAoffmsk is set (cleared
	; at every interrupt entry). | OPTM
		TST.W	DMAoffmsk-DB(A6)		;channel stopped in this tick? | OPTM
		BEQ.S	.dofx_nostamp		;(no stop: 22 cycles) | OPTM
		MOVE.L	$dff004-$dff0a0(A3),DMAfxpos-DB(A6)	;VPOSR:VHPOSR before the period writes | OPTM
		ST	DMAoffmsk-DB(A6)		;high byte: DMAfxpos valid | OPTM
		.dofx_nostamp:
	ENDC
	IFNE OPT_UPVF
		OPT_UPDV	0
		OPT_UPDV	1
		OPT_UPDV	2
		OPT_UPDV	3
	ELSE
		OPT_UPDF	0
		OPT_UPDF	1
		OPT_UPDF	2
		OPT_UPDF	3
	ENDC
		RTS
		.dofx_fpage:			;as .dofx_loop2 with a cache hit | OPTM
		MOVE.W	D5,D0			;(page 0 again if _PlayNote left 0) | OPTM
		BNE.S	.dofx_fxpage
		MOVEA.L	fxcache_ptr-DB(A6),A3
		MOVE.W	fxcache_adv-DB(A6),D6
		BRA.W	.dofx_ftrk
		.dofx_fxpage:
		CMP.W	fxcache_top-DB(A6),D5
		BHI.S	.dofx_fnocache
		ADD.W	D0,D0
		ADD.W	D0,D0
		LEA	fxcache_ptr-DB(A6),A0
		MOVEA.L	0(A0,D0.W),A3		;extra page | OPTM
		MOVEQ	#2,D6			;extra pages: 2 bytes/track | OPTM
		BRA.W	.dofx_ftrk
		.dofx_fnocache:			;extra page not cached (page > 3) | OPTM
	IFNE OPT_FXLIVE
		ST	fxlive-DB(A6)		;effect ticks: all pages | OPTM
	ENDC
		MOVE.W	fxplineblk-DB(A6),D0
		BSR.W	GetBlockAddr
		MOVE.W	D5,D1
		MOVE.W	fxplineblk+2-DB(A6),D2
		BSR.W	GetCmdPointer		;A0 = block -> cmd ptr, D6 | OPTM
		MOVEA.L	A0,A3
		BRA.W	.dofx_ftrk
	IFNE OPT_ROWDFX
	; -------- OPTM_ROW_DOFX: row tick entry from _IntHandler (.plr_advf), the
	; fast path conditions hold (as .dofx_rowok), D3 = counter = 0. | OPTM
		.dofx_row4:
		SF	dofx_dirty-DB(A6)		;valid until the next DoPreFXLoop | OPTM
	IFNE HOLD
		MOVEQ	#0,D0			;clear trk_fxtype now, as HoldAndFade | OPTM
		MOVE.B	D0,t03d+0*T03SZ+trk_fxtype-DB(A6)	;does in loop 1 | OPTM
		MOVE.B	D0,t03d+1*T03SZ+trk_fxtype-DB(A6)			; | OPTM
		MOVE.B	D0,t03d+2*T03SZ+trk_fxtype-DB(A6)			; | OPTM
		MOVE.B	D0,t03d+3*T03SZ+trk_fxtype-DB(A6)			; | OPTM
	ENDC
	IFNE OPT_FXDEAD
		MOVEA.L	#FXD_ALL,A1		;first tick of the row | OPTM
		BTST	#5,msng_flags(A4)	;FLAG_STSLIDE: no slides on tick 0 | OPTM
		BNE.S	.dofx_r4sl			; | OPTM
	ENDC
	IFNE OPT_FXLIVE
	IFNE HOLD
		MOVE.B	D0,fxlive-DB(A6)		;pages with work: set by the scan | OPTM
	ELSE
		CLR.B	fxlive-DB(A6)		;pages with work: set by the scan | OPTM
	ENDC
	ENDC
		BRA.W	.dofx_fast			; | OPTM
	IFNE OPT_FXDEAD
		.dofx_r4sl:
		MOVEA.L	#FXD_SL0,A1			; | OPTM
	IFNE OPT_FXLIVE
		MOVE.B	#$FE,fxlive-DB(A6)	;slides skipped now: the first fx tick sets fxlive | OPTM
	ENDC
		BRA.W	.dofx_fast			; | OPTM
	ENDC
	ENDC
		.dofx_check:			;dofx_dirty set: fast path still valid? | OPTM
	IFNE OPT_FXROWOK
	; dofx_dirty = 1: row tick of 4 tracks (_IntHandler checked playtracks,
	; DoPreFXLoop set fxcache_key = mmd_pblock:pline, AdvSngPtr then set
	; fxplineblk to the same; nothing else in between changes them). | OPTM
	IFEQ OPT_FXLIVE
		BGT.S	.dofx_rowok		;(flags of TST.B dofx_dirty) | OPTM
	ELSE
		BGT.S	.dofx_lrok		;(flags of TST.B dofx_dirty) | OPTM
	ENDC
	ENDC
		CMP.W	#4,playtracks-DB(A6)
		BNE.S	.dofx_slow		;not 4 tracks: loops below | OPTM
		MOVE.L	fxplineblk-DB(A6),D0
		CMP.L	fxcache_key-DB(A6),D0
		BNE.S	.dofx_slow		;cache miss: loops below (refill) | OPTM
	IFNE OPT_FXLIVE
	; -------- OPTM_FX_LIVE: the mask of this tick (as .dofx_mask, which comes after
	; the dofx_dirty test there) and fxlive for the scan to fill. | OPTM
		.dofx_lrok:
		TST.B	D3			; | OPTM
		BNE.S	.dofx_lrcnt		;fx tick (first fast one after a miss) | OPTM
		MOVEA.L	#FXD_ALL,A1		;first tick of the row | OPTM
		BTST	#5,msng_flags(A4)	;FLAG_STSLIDE: no slides on tick 0 | OPTM
		BEQ.S	.dofx_lr0			; | OPTM
		MOVEA.L	#FXD_SL0,A1			; | OPTM
		MOVE.B	#$FE,fxlive-DB(A6)	;slides skipped now: the first fx tick sets fxlive | OPTM
		BRA.S	.dofx_lrdy			; | OPTM
		.dofx_lrcnt:
		MOVEA.L	#FXD_CNT,A1		;counter > 0 | OPTM
		.dofx_lr0:
		CLR.B	fxlive-DB(A6)		;pages with work: set by the scan | OPTM
		.dofx_lrdy:
	ENDC
	IFNE OPT_FXROWOK
		.dofx_rowok:
	ENDC
		SF	dofx_dirty-DB(A6)		;valid until the next DoPreFXLoop | OPTM
	IFNE HOLD
		MOVEQ	#0,D0			;clear trk_fxtype now, as HoldAndFade | OPTM
		MOVE.B	D0,t03d+0*T03SZ+trk_fxtype-DB(A6)	;does in loop 1 | OPTM
		MOVE.B	D0,t03d+1*T03SZ+trk_fxtype-DB(A6)
		MOVE.B	D0,t03d+2*T03SZ+trk_fxtype-DB(A6)
		MOVE.B	D0,t03d+3*T03SZ+trk_fxtype-DB(A6)
	ENDC
		BRA.W	.dofx_fast
		.dofx_slow:			;(dofx_dirty stays set) | OPTM
	ENDC
	IFNE HOLD
	IFNE OPTM_UNROLL_TRACKS
	; Loop 1: Hold/Fade hANDling, unrolled | OPTM
		CMP.W	#4,playtracks-DB(A6)	;unrolled code is for 4 tracks only | OPTM
		BNE.S	.dofx_holdloop
		OPT_HOLDTRK	0
		OPT_HOLDTRK	1
		OPT_HOLDTRK	2
		OPT_HOLDTRK	3
		BRA.S	.dofx_holddone
		.dofx_holdloop:
	ENDC
		LEA	trackdataptrs-DB(A6),A1
	; Loop 1: Hold/Fade hANDling
		MOVEQ	#0,D7			;cLEAr track count
		.dofx_loop1:
		MOVEA.L	(A1)+,A5
		BSR.W	HoldAndFade
		ADDQ.W	#1,D7
		CMP.W	playtracks-DB(A6),D7
		BLT.S	.dofx_loop1
	IFNE OPTM_UNROLL_TRACKS
		.dofx_holddone:
	ENDC
	ENDC
	; Loop 2: Track commAND hANDling
		MOVEQ	#0,D5			;commAND page count
		.dofx_loop2:
	IFNE OPTM_CACHE_ROW_PTRS
		CMP.W	fxcache_top-DB(A6),D5
		BHI.S	.dofx_nocache		;page not cached | OPTM
		MOVE.L	fxplineblk-DB(A6),D0
		CMP.L	fxcache_key-DB(A6),D0
		BNE.S	.dofx_nocache		;miss | OPTM
		MOVE.W	D5,D0
		BNE.S	.dofx_hitpage
		MOVEA.L	fxcache_ptr-DB(A6),A3	;hit | OPTM
		MOVE.W	fxcache_adv-DB(A6),D6
		BRA.S	.dofx_tracks
		.dofx_hitpage:
		ADD.W	D0,D0
		ADD.W	D0,D0
		LEA	fxcache_ptr-DB(A6),A0
		MOVEA.L	0(A0,D0.W),A3		;hit, extra page | OPTM
		MOVEQ	#2,D6			;extra pages: 2 bytes/track
		BRA.S	.dofx_tracks
		.dofx_nocache:
	ENDC
		MOVE.W	fxplineblk-DB(A6),D0
		BSR.W	GetBlockAddr
		MOVEA.L	A0,A3
	IFNE OPTM_CACHE_ROW_PTRS
		TST.W	D5
		BNE.S	.dofx_sbd_mmD0		;dims already set for page 0 | OPTM
	ENDC
	IFNE PLAYMMD0
		CMP.B	#'1',3(A2)
		BGE.S	.dofx_sbd_nommD0
		BSR.W	StoreBlkDimsMMD0
		BRA.S	.dofx_sbd_mmD0
		.dofx_sbd_nommD0:
	ENDC
		BSR.W	StoreBlockDims
		.dofx_sbd_mmD0:
		MOVE.W	D5,D1
		MOVE.W	fxplineblk+2-DB(A6),D2
		MOVEA.L	A3,A0
		BSR.W	GetCmdPointer
		MOVEA.L	A0,A3
	IFNE OPTM_CACHE_ROW_PTRS
		TST.W	D5
		BNE.S	.dofx_tracks
		MOVE.L	fxplineblk-DB(A6),fxcache_key-DB(A6) ;fill cache | OPTM
		MOVE.L	A3,fxcache_ptr-DB(A6)
		MOVE.W	D6,fxcache_adv-DB(A6)
		CLR.W	fxcache_top-DB(A6)
		.dofx_tracks:
	ENDC
	IFNE OPTM_UNROLL_TRACKS
		CMP.W	#4,playtracks-DB(A6)	;unrolled code is for 4 tracks only | OPTM
		BNE.W	.dofx_fxloop
		OPT_FXTRK	0			;unrolled | OPTM
		OPT_FXTRK	1
		OPT_FXTRK	2
		OPT_FXTRK	3
		ADDQ.W	#1,D5
		CMP.W	numpages-DB(A6),D5
		BLS.W	.dofx_loop2		;longer loop body | OPTM
	; Loop 3: Updating audio hardware, unrolled | OPTM
		OPT_UPDTRK	0
		OPT_UPDTRK	1
		OPT_UPDTRK	2
		OPT_UPDTRK	3
		RTS
		.dofx_fxloop:
	ENDC
		MOVEQ	#0,D7			;cLEAr track count
		LEA	trackdataptrs-DB(A6),A1
		.dofx_loop2_1:
		MOVEA.L	(A1)+,A5
	IFNE OPTM_SKIP_EMPTY_FX*(1-PLAYMMD0)
		MOVE.W	(A3),D4			;cmd+data (word aligned in MMD1/2)
		BEQ.S	.dofx_lenD2_1		;00 00: no-op | OPTM
	ENDC
	IFNE OPTM_SKIP_EMPTY_FX
		TST.B	trk_fxtype(A5)
		BNE.S	.dofx_lenD2_1		;skip | OPTM
	ENDC
		MOVEQ	#0,D4
		MOVE.B	(A3),D0			;commAND #
		MOVE.B	1(A3),D4			;data byte
	IFNE PLAYMMD0
		CMP.B	#3,D6			;if adv == 3 -> MMD0
		BNE.S	.dofx_mmD12mask
		AND.W	#$0F,D0
		BRA.S	.dofx_mmD0maskd
		.dofx_mmD12mask:
	ENDC
		AND.W	#$1F,D0
		.dofx_mmD0maskd:
	IFNE OPTM_SKIP_EMPTY_FX
		BNE.S	.dofx_chfx		;cmd <> 0 (Z from AND) | OPTM
		TST.B	D4
		BEQ.S	.dofx_lenD2_1		;00 00: no-op | OPTM
	ENDC
	IFEQ OPTM_SKIP_EMPTY_FX
		TST.B	trk_fxtype(A5)
		BGT.S	.dofx_lenD2_1		;1 = skip
		BNE.S	.dofx_lenD2_1
	ENDC
		.dofx_chfx:
		BSR.W	ChannelFX
		.dofx_lenD2_1:
		ADDA.W	D6,A3			;next track...
		ADDQ.W	#1,D7
		CMP.W	playtracks-DB(A6),D7
		BLT.S	.dofx_loop2_1
		ADDQ.W	#1,D5
		CMP.W	numpages-DB(A6),D5
		BLS.W	.dofx_loop2
	; Loop 3: Updating audio hardware
		MOVEQ	#0,D7			;cLEAr track count
		LEA	trackdataptrs-DB(A6),A1
		.dofx_loop3:
		MOVEA.L	(A1)+,A5
	IFNE HOLD
		TST.B	trk_fxtype(A5)
		BNE.S	.dofx_lenD3		;only in case 0 (norm)
	ENDC
	IFEQ HOLD
		CMP.W	#4,D7
		BGE.S	.dofx_stopl3
	ENDC
		BSR.W	UpdatePerVol
		.dofx_lenD3:
		ADDQ.W	#1,D7
		CMP.W	playtracks-DB(A6),D7
		BLT.S	.dofx_loop3
		.dofx_stopl3:
		RTS

; *******************************************************************
; GetCmdPointer: Return commAND pointer for track 0
; *******************************************************************
; args:		A0 = block pointer
;		D1 = page number
;		D2 = line number
;		A2 = module
; result:		A0 = commAND pointer (i.e. trk 0 note + 2)
;		D6 = track advance (bytes)
; scratches:	D0, D1, D2, A0
; Note: no num_pages check! If numpages > 0 it can be assumed that
; extra pages exist.
GetCmdPointer:
	IFNE PLAYMMD0
		CMP.B	#'1',3(A2)
		BLT.S	.GetCmdPtrMMD0
	ENDC
		MULU	(A0),D2			;D2 = line # * numtracks
		ADD.L	D2,D2			;D2 *= 2...
		SUBQ.W	#1,D1
		BMI.S	.gcp_page0
		MOVEA.L	4(A0),A0
		MOVEA.L	12(A0),A0
		ADD.W	D1,D1
		ADD.W	D1,D1
		MOVEA.L	4(A0,D1.W),A0		;commAND data
		ADDA.L	D2,A0
		MOVEQ	#2,D6
		RTS
		.gcp_page0:
		ADD.L	D2,D2			;D2 *= 4
		LEA	10(A0,D2.L),A0		;offs: 4 = header, 2 = note
		MOVEQ	#4,D6			;track advance (bytes)
		RTS
	IFNE PLAYMMD0
		.GetCmdPtrMMD0:
		MOVEQ	#0,D0
		MOVE.B	(A0),D0			;get numtracks
		MULU	D0,D2			;line # * numtracks
		MOVE.W	D2,D0
		ADD.W	D2,D2
		ADD.W	D0,D2			; *= 3...
		LEA	3(A0,D2.L),A0		;offs: 2 = header, 1 = note
		MOVEQ	#3,D6
		RTS
	ENDC

; *******************************************************************
; GetBlockAddr: Return pointer to block
; *******************************************************************
; args:		D0 = block number
; result:		A0 = block pointer
; scratches:	D0, A0
GetBlockAddr:
		MOVEA.L	mmd_blockarr(A2),A0
		ADD.W	D0,D0
		ADD.W	D0,D0
		MOVEA.L	0(A0,D0.W),A0
		RTS

; *******************************************************************
; GetNoteDataAddr: Check & return ADDr. of current note
; *******************************************************************
;args:		D0 = pblock	A6 = DB
;returns:		A3 = ADDress
;scratches:	D0, A0, D1
GetNoteDataAddr:
		BSR.W	GetBlockAddr
		MOVEA.L	A0,A3
	IFNE PLAYMMD0
		CMP.B	#'1',3(A2)
		BLT.S	.GetNDAddrMMD0
	ENDC
		BSR.W	StoreBlockDims
		MOVE.W	numlines-DB(A6),D1
		MOVE.W	mmd_pline(A2),D0
		CMP.W	D1,D0			;check if block end exceeded...
		BLS.S	.plr_nolinex
		MOVE.W	D1,D0
		.plr_nolinex:
		ADD.W	D0,D0
		ADD.W	D0,D0			;D0 = D0 * 4
		MULU	numtracks-DB(A6),D0
		LEA	8(A3,D0.L),A3		;ADDress of current note
		RTS

	IFNE PLAYMMD0
		.GetNDAddrMMD0:	BSR.W	StoreBlkDimsMMD0
		MOVE.W	numlines-DB(A6),D1
		MOVE.W	mmd_pline(A2),D0
		CMP.W	D1,D0			;check if block end exceeded...
		BLS.S	.plr_nolinex2
		MOVE.W	D1,D0
		.plr_nolinex2:
		MOVE.W	D0,D1
		ADD.W	D0,D0
		ADD.W	D1,D0			;D0 = D0 * 3
		MULU	numtracks-DB(A6),D0
		LEA	2(A3,D0.L),A3		;ADDress of current note
		RTS
	ENDC

; *******************************************************************
; StoreBlockDims: Store block dimensions
; *******************************************************************
; args:		A0 = block ptr, A6 = DB
; scratches:	D0, A0
StoreBlockDims:
	IFNE OPTM_ROW_CURSOR
		MOVE.L	A0,dims_blk-DB(A6)		;dims below are this block's | OPTM
		MOVEQ	#0,D0
		MOVE.W	(A0),D0			;numtracks | OPTM
		LSL.L	#2,D0
		MOVE.L	D0,rowstride-DB(A6)		;bytes per line (MMD1/2) | OPTM
	ENDC
		MOVE.L	(A0)+,numtracks-DB(A6)	;numtracks & lines
		MOVE.W	numtracks-DB(A6),D0		;tracks beyond MAX_NUMTRACKS have no
		CMP.W	#MAX_NUMTRACKS,D0		;struct in trackdataptrs: don't play
		BLS.S	.Sbd_trkok		;them, only step over them (numtracks)
		MOVEQ	#MAX_NUMTRACKS,D0
		.Sbd_trkok:
		MOVE.W	D0,playtracks-DB(A6)
		TST.L	(A0)			;BlockInfo
		BEQ.S	.Sbd_1page
		MOVEA.L	(A0),A0
		MOVE.L	12(A0),D0			;BlockInfo.pagetable
		BEQ.S	.Sbd_1page
		MOVEA.L	D0,A0
		MOVE.W	(A0),numpages-DB(A6)	;num_pages
	IFNE OPTM_ROW_CURSOR
		MOVE.L	A0,pagetbl-DB(A6)		;for the extra pages | OPTM
	ENDC
		RTS
		.Sbd_1page:
		CLR.W	numpages-DB(A6)
		RTS

	IFNE PLAYMMD0
StoreBlkDimsMMD0:
	IFNE OPTM_ROW_CURSOR
		MOVE.L	A0,dims_blk-DB(A6)		;dims below are this block's | OPTM
	ENDC
		CLR.W	numpages-DB(A6)
		MOVEQ	#0,D0
		MOVE.B	(A0)+,D0			;numtracks
		MOVE.W	D0,numtracks-DB(A6)
		CMP.W	#MAX_NUMTRACKS,D0		;see StoreBlockDims
		BLS.S	.Sbd0_trkok
		MOVEQ	#MAX_NUMTRACKS,D0
		.Sbd0_trkok:
		MOVE.W	D0,playtracks-DB(A6)
		MOVE.B	(A0),D0			;numlines
		MOVE.W	D0,numlines-DB(A6)
		RTS
	ENDC

; *******************************************************************
; HoldAndFade: HANDle hold/fade
; *******************************************************************
; args:		A5 = track data
;		A6 = DB
;		D7 = track #
; scratches:	D0, D1, A0

	IFNE HOLD
HoldAndFade:
	IFNE TRKCHK
		CMP.W	#4,D7
		BGE.W	.plr_haf_midi		;no non-MIDI effects in tracks 4 - 15
	ENDC
		TST.B	trk_noteoffcnt(A5)
		BMI.S	.plr_haf_noholdexp
		SUBQ.B	#1,trk_noteoffcnt(A5)
		BPL.S	.plr_haf_noholdexp
	IFNE OPT_HOLDI
		.plr_haf_hend:			;(OPTM_HOLD_INLINE: hold just ended) | OPTM
	ENDC
	IFNE SYNTH
		TST.B	trk_synthtype(A5)		;synth/hybrid??
		BEQ.S	.plr_nosyndec
		MOVE.B	trk_decay(A5),trk_volcmd+1(A5) ;set volume commAND pointer
		CLR.B	trk_volwait(A5)		;abort WAI
		BRA.S	.plr_haf_noholdexp
	ENDC
		.plr_nosyndec:
		MOVE.B	trk_decay(A5),trk_fadespd(A5)	;set fade...
		BNE.S	.plr_haf_noholdexp		;if > 0, don't stop sound
		MOVEQ	#0,D0
		BSET	D7,D0
		MOVE.W	D0,$dff096		;shut DMA...
		.plr_haf_noholdexp:
		MOVE.B	trk_fadespd(A5),D0		;fade??
		BEQ.S	.plr_haf_dofx		;no.
		SUB.B	D0,trk_prevvol(A5)
		BPL.S	.plr_nofade2low
		CLR.B	trk_prevvol(A5)
		CLR.B	trk_fadespd(A5)		;fade no more
		.plr_nofade2low:
		.plr_haf_dofx:
		CLR.B	trk_fxtype(A5)
		.plr_haf_RTS:
		RTS
		.plr_haf_midi:
		ST	trk_fxtype(A5)
		RTS
	IFNE OPT_HOLDI
OPT_HAFADE	EQU	HoldAndFade\.plr_haf_noholdexp	;fade part (A5 = track) | OPTM
OPT_HAFEND	EQU	HoldAndFade\.plr_haf_hend	;hold end, then fade (A5, D7 = track) | OPTM
	ENDC
;hold
	ENDC

; *******************************************************************
; ChannelFX:	Do an effect on a channel
; *******************************************************************
;args:		D3 = counter
;		A4 = song struct	D4 = commAND qual (long, byte used)
;		A5 = track data ptr	
;		A6 = DB		D0 = commAND (long, byte used)
;		D7 = track (channel) number
;scratches:	D0, D1, D4, A0

ChannelFX:
		ADD.B	D0,D0	;* 2
		MOVE.W	.fx_table(PC,D0.W),D0
		JMP	.fxs(PC,D0.W)
		.fx_table:
		DC.W	.fx_00-.fxs,.fx_01-.fxs,.fx_02-.fxs,.fx_03-.fxs,.fx_04-.fxs
		DC.W	.fx_05-.fxs,.fx_06-.fxs,.fx_07-.fxs,.fx_xx-.fxs,.fx_xx-.fxs
		DC.W	.fx_0a-.fxs,.fx_xx-.fxs,.fx_0c-.fxs,.fx_0d-.fxs,.fx_xx-.fxs
		DC.W	fx_0f-.fxs
		DC.W	.fx_10-.fxs,.fx_11-.fxs,.fx_12-.fxs,.fx_13-.fxs,.fx_14-.fxs
		DC.W	.fx_xx-.fxs,.fx_xx-.fxs,.fx_xx-.fxs,.fx_18-.fxs,.fx_xx-.fxs
		DC.W	.fx_1a-.fxs,.fx_1b-.fxs,.fx_xx-.fxs,.fx_xx-.fxs,.fx_xx-.fxs
		DC.W	.fx_1f-.fxs
		.fxs:
	; **************************************** Effect 01 ******
		.fx_01:
		TST.B	D3
		BNE.S	.fx_01nocnt0
		BTST	#5,msng_flags(A4)		;FLAG_STSLIDE??
		BNE.S	.fx_01RTS
		.fx_01nocnt0:
		MOVE.W	trk_prevper(A5),D0
		SUB.W	D4,D0
		CMP.W	#113,D0
		BGE.S	.fx_01noovf
		MOVE.W	#113,D0
		.fx_01noovf:
		MOVE.W	D0,trk_prevper(A5)
		.fx_xx:			;.fx_xx is just a RTS
		.fx_01RTS: RTS
	; **************************************** Effect 11 ******
		.fx_11:
		TST.B	D3
		BNE.S	.fx_11RTS
		SUB.W	D4,trk_prevper(A5)
		.fx_11RTS: RTS
	; **************************************** Effect 02 ******
		.fx_02:
		TST.B	D3
		BNE.S	.fx_02nocnt0
		BTST	#5,msng_flags(A4)
		BNE.S	.fx_02RTS
		.fx_02nocnt0:
		ADD.W	D4,trk_prevper(A5)
		.fx_02RTS: RTS
	; **************************************** Effect 12 ******
		.fx_12:
		TST.B	D3
		BNE.S	.fx_12RTS
		ADD.W	D4,trk_prevper(A5)
		.fx_12RTS: RTS
	; **************************************** Effect 00 ******
		.fx_00:
		TST.B	D4			;both fxqualifiers are 0s: no arpeggio
		BEQ.S	.fx_00RTS
	IFEQ OPTM_NO_DIVU
		MOVE.L	D3,D0
		DIVU	#3,D0
		SWAP	D0
	ENDC
	IFNE OPTM_NO_DIVU
		LEA	mod3tab(PC),A0
		MOVEQ	#0,D0
		MOVE.B	0(A0,D3.W),D0		;D3 mod 3 | OPTM
	ENDC
		SUBQ.B	#1,D0
		BGT.S	.fx_arp2
		BLT.S	.fx_arp0
		AND.B	#$0f,D4
		BRA.S	.fx_doarp
		.fx_arp0:
		LSR.B	#4,D4
		BRA.S	.fx_doarp
		.fx_arp2:
		MOVEQ	#0,D4
		.fx_doarp:
		MOVE.B	(A5),D0
		SUBQ.B	#1,D0			;-1 to make it 0 - 127
		ADD.B	msng_playtransp(A4),D0	;ADD play tranSPose
		ADD.B	trk_stransp(A5),D0		;ADD instrument tranSPose
		ADD.B	D0,D4
		MOVE.L	trk_periodtbl(A5),D1
		BEQ.S	.fx_00RTS
		MOVEA.L	D1,A0
		ADD.B	D0,D0
		MOVE.W	0(A0,D0.W),D0		;base note period
		ADD.B	D4,D4
		SUB.W	0(A0,D4.W),D0		;calc difference from base note
		MOVE.W	D0,trk_arpadjust(A5)
		.fx_00RTS: RTS
	; **************************************** Effect 04 ******
		.fx_14:
		MOVE.B	#6,trk_vibshift(A5)
		BRA.S	.vib_cont
		.fx_04:
		MOVE.B	#5,trk_vibshift(A5)
		.vib_cont:
		TST.B	D3
		BNE.S	.nonvib
		MOVE.B	D4,D1
		BEQ.S	.nonvib
		AND.W	#$0f,D1
		BEQ.S	.plr_chgvibSPd
		MOVE.W	D1,trk_vibrsz(A5)
		.plr_chgvibSPd:
		AND.B	#$f0,D4
		BEQ.S	.nonvib
		LSR.B	#3,D4
		AND.B	#$3e,D4
		MOVE.B	D4,trk_vibrspd(A5)
		.nonvib:
		MOVE.B	trk_vibroffs(A5),D0
		LSR.B	#2,D0
		AND.W	#$1f,D0
		MOVEQ	#0,D1
		LEA	sinetable(PC),A0
		MOVE.B	0(A0,D0.W),D0
		EXT.W	D0
		MULS	trk_vibrsz(A5),D0
		MOVE.B	trk_vibshift(A5),D1
		ASR.W	D1,D0
		MOVE.W	D0,trk_vibrAdjust(A5)
		MOVE.B	trk_vibrspd(A5),D0
		ADD.B	D0,trk_vibroffs(A5)
		.fx_04RTS: RTS
	; **************************************** Effect 06 ******
		.fx_06:
		TST.B	D3
		BNE.S	.fx_06nocnt0
		BTST	#5,msng_flags(A4)
		BNE.S	.fx_04RTS
		.fx_06nocnt0:
		BSR.S	.plr_voLSLide		;Volume slide
		BRA.S	.nonvib			;+ ViBRAto
	; **************************************** Effect 07 ******
		.fx_07:
		TST.B	D3
		BNE.S	.nontre
		MOVE.B	D4,D1
		BEQ.S	.nontre
		AND.W	#$0f,D1
		BEQ.S	.plr_chgtreSPd
		MOVE.W	D1,trk_tremsz(A5)
		.plr_chgtreSPd:
		AND.B	#$f0,D4
		BEQ.S	.nontre
		LSR.B	#2,D4
		AND.B	#$3e,D4
		MOVE.B	D4,trk_tremspd(A5)
		.nontre:
		MOVE.B	trk_tremoffs(A5),D0
		LSR.B	#3,D0
		AND.W	#$1f,D0
		LEA	sinetable(PC),A0
		MOVE.B	0(A0,D0.W),D1
		EXT.W	D1
		MULS	trk_tremsz(A5),D1
		ASR.W	#7,D1
		MOVE.B	trk_tremspd(A5),D0
		ADD.B	D0,trk_tremoffs(A5)
		ADD.B	trk_prevvol(A5),D1
		BPL.S	.tre_pos
		MOVEQ	#0,D1
		.tre_pos:
		CMP.B	#64,D1
		BLE.S	.tre_no2hi
		MOVEQ	#64,D1
		.tre_no2hi:
		MOVE.B	D1,trk_tempvol(A5)
		RTS
	; ********* VOLUME SLIDE FUNCTION *************************
		.plr_voLSLide:
		MOVE.B	D4,D0
		MOVEQ	#0,D1
		MOVE.B	trk_prevvol(A5),D1		;MOVE previous vol to D1
		AND.B	#$f0,D0
		BNE.S	.crescendo
		SUB.B	D4,D1			;SUB from prev. vol
		.voltest0:
		BPL.S	.novolover64
		MOVEQ	#0,D1			;volumes under zero not accepted
		BRA.S	.novolover64
		.crescendo:
		LSR.B	#4,D0
		ADD.B	D0,D1
		.voltest:
		CMP.B	#64,D1
		BLE.S	.novolover64
		MOVEQ	#64,D1
		.novolover64:
		MOVE.B	D1,trk_prevvol(A5)
		.voLSL_RTS: RTS
	; **************************************** Effect 0D/0A ***
		.fx_0a:
		.fx_0d:
		TST.B	D3
		BNE.S	.plr_voLSLide
		BTST	#5,msng_flags(A4)
		BEQ.S	.plr_voLSLide
		RTS
	; **************************************** Effect 05 ******
		.fx_05:
		TST.B	D3
		BNE.S	.fx_05nocnt0
		BTST	#5,msng_flags(A4)
		BNE.S	.fx_05RTS
		.fx_05nocnt0:
		BSR.S	.plr_voLSLide
		BRA.S	.fx_03nocnt0
		.fx_05RTS: RTS
	; **************************************** Effect 1A ******
		.fx_1a:
		TST.B	D3
		BNE.S	.voLSL_RTS
		MOVE.B	trk_prevvol(A5),D1
		ADD.B	D4,D1
		BRA.S	.voltest
	; **************************************** Effect 1B ******
		.fx_1b:
		TST.B	D3
		BNE.S	.voLSL_RTS
		MOVE.B	trk_prevvol(A5),D1
		SUB.B	D4,D1
		BRA.S	.voltest0
	; **************************************** Effect 03 ******
		.fx_03:
		TST.B	D3
		BNE.S	.fx_03nocnt0
		BTST	#5,msng_flags(A4)
		BNE.S	.fx_03RTS
		.fx_03nocnt0:
		MOVE.W	trk_porttrgper(A5),D0	;D0 = target period
		BEQ.S	.fx_03RTS
		MOVE.W	trk_prevper(A5),D1		;D1 = curr. period
		MOVE.B	trk_prevportspd(A5),D4	;get prev. SPeed
		CMP.W	D0,D1
		BHI.S	.Subper			;curr. period > target period
		ADD.W	D4,D1			;ADD the period
		CMP.W	D0,D1
		BGE.S	.targreached
		BRA.S	.targnreach
		.Subper:
		SUB.W	D4,D1			;SUBtract
		CMP.W	D0,D1			;compare current period to target period
		BGT.S	.targnreach
		.targreached:
		MOVE.W	trk_porttrgper(A5),D1	;EVENtually push target period
		CLR.W	trk_porttrgper(A5)		;now we can forget everything
		.targnreach:
		MOVE.W	D1,trk_prevper(A5)
		.fx_03RTS: RTS
	; **************************************** Effect 13 ******
		.fx_13:
		CMP.B	#3,D3
		BGE.S	.fx_13RTS			;if counter < 3
		NEG.W	D4
		MOVE.W	D4,trk_vibrAdjust(A5)	;SUBtract effect qual...
		.fx_13RTS: RTS
	; *********************************************************
		.fx_0c:
		TST.B	D3
		BNE.S	.fx_13RTS
		.dvc_0:
		MOVE.B	trk_prevvol(A5),D1
		RTS
	; **************************************** Effect 10 ******
		.fx_10:
		RTS
	; **************************************** Effect 18 ******
		.fx_18:
		CMP.B	D4,D3
		BNE.S	.fx_18RTS
		CLR.B	trk_prevvol(A5)
		.fx_18RTS: RTS
	; **************************************** Effect 1F ******
		.fx_1f:
	IFNE OPT_FXLIVE
		ST	fxlive-DB(A6)		;can play a note: DoFX reads all pages | OPTM
	ENDC
		MOVE.B	D4,D1
		LSR.B	#4,D4			;note delay
		BEQ.S	.nonotedelay
		CMP.B	D4,D3			;compare to counter
		BLT.S	.fx_18RTS			;tick not reached
		BNE.S	.nonotedelay
		BRA	fx_0f\.playfxnote		;trigger note
		.nonotedelay:
		AND.W	#$0f,D1			;retrig?
		BEQ.S	.fx_18RTS
	; (OPTM_NO_DIVU keeps this DIVU: a per-track countdown is not exact when
	; the same track has 1F on two command pages. 1F is rare.) | OPTM
		MOVEQ	#0,D0
		MOVE.B	D3,D0
		DIVU	D1,D0
		SWAP	D0			;get modulo of counter/tick
		TST.W	D0
		BNE.S	.fx_18RTS
		BRA	fx_0f\.playfxnote		;retrigger
	; **************************************** Effect 0E - SYNTHSOUND
	;	.fx_0e:
	;	MOVE.W	#$0F0F,$DFF180		; show rastertime left down to $12c
	;	.fx_0eRTS: RTS
	; **************************************** Effect 0F ******
	; see below...
	; *********************************************************

; *******************************************************************
; UpdatePerVol:	Update audio registers (period & volume) after FX
; *******************************************************************
; args:		A6 = DB	D7 = channel #
;		A5 = track data
; scratches:	D0, D1, A0, D5
UpdatePerVol:
		MOVE.W	trk_prevper(A5),D5
	IFNE SYNTH
		MOVE.L	trk_synthptr(A5),D0
		BEQ.S	.plr_upv_nosynth
		MOVE.L	A1,-(SP)
		BSR.W	synth_start
		MOVE.L	(SP)+,A1
	ENDC
		.plr_upv_nosynth:
		ADD.W	trk_vibrAdjust(A5),D5
		SUB.W	trk_arpadjust(A5),D5
		CLR.L	trk_vibrAdjust(A5)		;CLR both adjusts
		MOVEA.L	trk_audioaddr(A5),A0
		MOVE.W	D5,ac_per(A0)		;push period
	IFEQ OPTM_UPDATEPERVOL*(1-RELVOL)
		MOVEQ	#0,D0
	ENDC
		MOVE.B	trk_tempvol(A5),D0
		BPL.S	.plr_upv_setvol
		MOVE.B	trk_prevvol(A5),D0
		.plr_upv_setvol:
		ST	trk_tempvol(A5)
	; -------- GetRelVol: Calculate track volume -----------------------------
	; track # = D7, note vol = D0, song = A4
	IFNE RELVOL
		MULU	trk_trackvol(A5),D0		;D0 = master v. * track v. * volume
		LSR.W	#8,D0
	ENDC
		MOVE.B	D0,ac_vol+1(A0)
		RTS

; **** a separate routine for hANDling commAND 0F
fx_0f:
	IFNE OPT_FXLIVE
		ST	fxlive-DB(A6)		;can play a note: DoFX reads all pages | OPTM
	ENDC
		CMP.B	#$f1,D4
		BNE.S	.no0ff1
		CMP.B	#3,D3
		BEQ.S	.playfxnote
		RTS
		.no0ff1:
		CMP.B	#$f2,D4
		BNE.S	.no0ff2
		CMP.B	#3,D3
		BEQ.S	.playfxnote
		RTS
		.no0ff2:
		CMP.B	#$f3,D4
		BNE.S	.no0ff3
		MOVE.B	D3,D0
		BEQ.S	.cF_RTS
		AND.B	#1,D0			;is 2 or 4
		BNE.S	.cF_RTS
		.playfxnote:
	IFNE OPT_HMASK
		ST	hfmask-DB(A6)		;a note sets the hold: full tests | OPTM
	ENDC
		MOVEQ	#0,D1
		MOVE.B	trk_currnote(A5),D1		;get note # of curr. note
		BEQ.S	.cF_RTS
		MOVE.B	trk_noteoffcnt(A5),D0	;get hold counter
		BMI.S	.pfxn_nohold		;no hold, or hold over
		ADD.B	D3,D0			;increase by counter val
		BRA.S	.pfxn_hold
		.pfxn_nohold:
		MOVE.B	trk_inithold(A5),D0		;get initial hold
		BNE.S	.pfxn_hold
		ST	D0
		.pfxn_hold:
		MOVE.B	D0,trk_noteoffcnt(A5)
		MOVEM.L	A1/A3/D3/D6,-(SP)
		MOVEQ	#0,D3
		MOVE.B	trk_previnstr(A5),D3	;AND prev. sample #
		MOVEA.L	trk_previnstra(A5),A3
		BSR	_PlayNote
		.pndone_0ff:
		MOVEM.L	(SP)+,A1/A3/D3/D6
		.cF_RTS:	RTS
		.no0ff3:
		CMP.B	#$f4,D4			;triplet cmd 1
		BNE.S	.no0ff4
	IFEQ OPTM_NO_DIVU
		MOVEQ	#0,D0
		MOVE.B	msng_tempo2(A4),D0
		DIVU	#3,D0
	ENDC
	IFNE OPTM_NO_DIVU
		LEA	div3tab(PC),A0
		MOVEQ	#0,D0
		MOVE.B	msng_tempo2(A4),D0
		MOVE.B	0(A0,D0.W),D0		;tempo2 / 3 | OPTM
	ENDC
		CMP.B	D0,D3
		BEQ.S	.playfxnote
		RTS
		.no0ff4:
		CMP.B	#$f5,D4			;triplet cmd 2
		BNE.S	.no0ff5
	IFEQ OPTM_NO_DIVU
		MOVEQ	#0,D0
		MOVE.B	msng_tempo2(A4),D0
		DIVU	#3,D0
	ENDC
	IFNE OPTM_NO_DIVU
		LEA	div3tab(PC),A0
		MOVEQ	#0,D0
		MOVE.B	msng_tempo2(A4),D0
		MOVE.B	0(A0,D0.W),D0		;tempo2 / 3 | OPTM
	ENDC
		ADD.W	D0,D0
		CMP.B	D0,D3
		BEQ.S	.playfxnote
		RTS
		.no0ff5:
		CMP.B	#$f8,D4			;f8 = filter off
		BEQ.S	.plr_filteroff
		CMP.B	#$f9,D4			;f9 = filter on
		BNE.S	.cF_RTS
		BCLR	#1,$bfe001
		BSET	#0,msng_flags(A4)
		RTS
		.plr_filteroff:
		BSET	#1,$bfe001
		BCLR	#0,msng_flags(A4)
		RTS

	IFEQ OPTM_DMA_WAIT
; -------- HANDLE DMA WAIT (PROCESSOR-INDEPENDENT) -----------------------
_Wait1line:
		MOVE.W	D0,-(SP)
		.Wl0:
		MOVE.B	$dff007,D0
		.Wl1:
		CMP.B	$dff007,D0
		BEQ.S	.Wl1
		DBF	D1,.Wl0
		MOVE.W	(SP)+,D0
		RTS
	IFEQ OPTM_UNROLL_TRACKS
		.pushnewvals:
		MOVEA.L	(A1)+,A5
		LSR.B	#1,D0
		bcc.S	.rpnewv
		MOVE.L	trk_sampleptr(A5),D1
		BEQ.S	.rpnewv
		MOVEA.L	trk_audioaddr(A5),A0
		MOVE.L	D1,ac_ptr(A0)
		MOVE.W	trk_samplelen(A5),ac_len(A0)
		.rpnewv:	RTS
	ENDC
	ENDC

	IFNE OPTM_DMA_WAIT
	IFEQ OPTM_OFFWAIT_FAST
OPT_DWO_LOOP	SET	1		;(no OPTM_OFFWAIT_FAST) | OPTM
	ENDC
	IFNE OPTM_OFFWAIT_FAST
OPT_DWO_LOOP	SET	0		;period loop of _DMAWaitOff needed? | OPTM
	IFGT MAX_NUMTRACKS-4
OPT_DWO_LOOP	SET	1		;for tracks >= 4 only | OPTM
	ENDC
; -------- OPTM_OFFWAIT_FAST: _DMAWaitOff's period loop, \1 = track # ----
OPT_DWOTRK:	MACRO
		LSR.W	#1,D5	; | OPTM
		BCC.S	.dwo_n\@			;not started | OPTM
		CMP.W	t03d+\1*T03SZ+trk_prevper-DB(A6),D2	; | OPTM
		BCC.S	.dwo_s\@	; | OPTM
		MOVE.W	t03d+\1*T03SZ+trk_prevper-DB(A6),D2	;new period is longer | OPTM
		.dwo_s\@:
	IFNE SYNTH
		TST.L	t03d+\1*T03SZ+trk_synthptr-DB(A6)	; | OPTM
		BEQ.S	.dwo_n\@	; | OPTM
		CMP.W	t03d+\1*T03SZ+trk_newper-DB(A6),D2	; | OPTM
		BCC.S	.dwo_n\@	; | OPTM
		MOVE.W	t03d+\1*T03SZ+trk_newper-DB(A6),D2	; | OPTM
	ENDC
		.dwo_n\@:
		ENDM
	ENDC
; -------- _DMAWaitOff: wait until the stopped channels are idle | OPTM --
; After DMA off Paula plays the current word to its end: up to 2 sample
; periods, the 2nd byte maybe with the new period already. If DMA goes on
; before that the channel does NOT restart and the note is lost, so the wait
; depends on the period: 2.25 * longest period + OPTM_DMA_WAIT_LINES*256 in
; 1/256 line (2 periods = 2.2555 * period), from the last DMA stop.
; args:	D0.W = started channels, D2.L = longest old period, A6 = DB
; trashes: D1, D2, D5, A1
_DMAWaitOff:
	IFNE OPTM_DMA_FASTEND
		CMP.W	#448,D2
		BHI.W	.DWO_fe			;a low note was fast-ended | OPTM
	ENDC
	IFNE OPTM_OFFWAIT_FAST
	; -------- OPTM_OFFWAIT_FAST: the loop below unrolled, fixed addresses
		MOVE.W	D0,D5	; | OPTM
		OPT_DWOTRK	0	; | OPTM
		OPT_DWOTRK	1	; | OPTM
		OPT_DWOTRK	2	; | OPTM
		OPT_DWOTRK	3	; | OPTM
	IFGT MAX_NUMTRACKS-4
	; MAX_NUMTRACKS > 4, CHECK=0: _PlayNote also sets DMAonmsk bits of tracks
	; >= 4 (not stopped). The loop below goes on with them, as without 13c. | OPTM
		TST.W	D5			;bits >= 4 left? | OPTM
		BEQ.S	.DWO_done			;no | OPTM
		LEA	t03d+4*T03SZ-DB(A6),A1	;5th struct, as the loop has it | OPTM
	ENDC
	ELSE
		LEA	t03d-DB(A6),A1
		MOVE.W	D0,D5
	ENDC
	IFNE OPT_DWO_LOOP
		.DWO_trk:
		LSR.W	#1,D5
		BCC.S	.DWO_next			;not started
		CMP.W	trk_prevper(A1),D2
		BCC.S	.DWO_synth
		MOVE.W	trk_prevper(A1),D2		;new period is longer
		.DWO_synth:
	IFNE SYNTH
		TST.L	trk_synthptr(A1)
		BEQ.S	.DWO_next
		CMP.W	trk_newper(A1),D2
		BCC.S	.DWO_next
		MOVE.W	trk_newper(A1),D2
	ENDC
		.DWO_next:
		LEA	T03SZ(A1),A1
		TST.W	D5
		BNE.S	.DWO_trk
	ENDC
	IFNE OPTM_OFFWAIT_FAST
		.DWO_done:
	ENDC
		CMP.W	#4095,D2			;not more than ~36 lines
		BLS.S	.DWO_max
		MOVE.W	#4095,D2
		.DWO_max:
		MOVE.W	D2,D1
		LSR.W	#2,D1
		ADD.W	D2,D2
		ADD.W	D1,D2			;2.25 * period
		ADD.W	#OPTM_DMA_WAIT_LINES<<8,D2
		.DWO_loop:
		MOVE.L	$dff004,D1		;VPOSR:VHPOSR now
		SUB.L	DMAoffpos-DB(A6),D1		;- at last stop
		AND.L	#$1FFFF,D1		;V8-V0, H8-H1
		CMP.L	#198<<8,D1
		BCS.S	.DWO_nowrap
		MOVEQ	#0,D5			;crossed end of frame
		MOVE.W	framelines-DB(A6),D5
		LSL.L	#8,D5
		ADD.L	D5,D1
		AND.L	#$1FFFF,D1
		.DWO_nowrap:
		CMP.L	D2,D1
		BCS.S	.DWO_loop			;not idle for sure yet
		RTS
	IFNE OPTM_DMA_FASTEND
	; -------- OPTM_DMA_FASTEND: D2 = 449, DMAoffbig = longest fast-ended old
	; period, DMAfepos = beam after the last AUDxPER = 124 write. Such a
	; channel is idle after the sample it was on (<= old period) + one more:
	; at 124, or at the new period if written before, or at the old period
	; if the 124 came after the 1st one ended (the delay since the stop).
	; So old + max(124, new, delay), * 1.133 (colour clocks -> 1/256 line,
	; 256/227 = 1.128; the delay is already in 1/256 line). The other stopped
	; channels (periods <= 448): 2.25 * max(449, new), as above. | OPTM
		.DWO_fe:
		LEA	t03d-DB(A6),A1		; | OPTM
		MOVE.W	D0,D5	; | OPTM
		MOVEQ	#124,D1			;longest new period, at least 124 | OPTM
		.DWO_ftrk:
		LSR.W	#1,D5
		BCC.S	.DWO_fnext			;not started | OPTM
		CMP.W	trk_prevper(A1),D1
		BCC.S	.DWO_fsynth
		MOVE.W	trk_prevper(A1),D1		; | OPTM
		.DWO_fsynth:
	IFNE SYNTH
		TST.L	trk_synthptr(A1)
		BEQ.S	.DWO_fnext
		CMP.W	trk_newper(A1),D1
		BCC.S	.DWO_fnext
		MOVE.W	trk_newper(A1),D1		; | OPTM
	ENDC
		.DWO_fnext:
		LEA	T03SZ(A1),A1
		TST.W	D5
		BNE.S	.DWO_ftrk
		CMP.W	#4095,D1
		BLS.S	.DWO_fpn
		MOVE.W	#4095,D1			; | OPTM
		.DWO_fpn:
		CMP.W	D1,D2
		BCC.S	.DWO_fd2
		MOVE.W	D1,D2			;max(449, new) | OPTM
		.DWO_fd2:
		MOVE.W	D2,D5
		LSR.W	#2,D5
		ADD.W	D2,D2
		ADD.W	D5,D2			;2.25 * max(449, new) | OPTM
		MOVEA.W	D1,A1			;longest new period | OPTM
	; delay = low 17 bits of fepos - offpos, + 1 frame if they borrow. A 124
	; write after the last stop gives a few lines; one before it (a later stop
	; of this tick was not fast-ended), also across a frame end, or a torn
	; beam read (256 lines off) gives >= 32 lines: no delay. | OPTM
		MOVE.L	#$1FFFF,D5
		AND.L	DMAfepos-DB(A6),D5		;beam after the 124 write | OPTM
		MOVE.L	#$1FFFF,D1
		AND.L	DMAoffpos-DB(A6),D1		;beam at the last stop | OPTM
		SUB.L	D1,D5			;delay of the 124 write | OPTM
		BCC.S	.DWO_fdw			;same frame (or written before) | OPTM
		MOVEQ	#0,D1			;crossed end of frame (or written before) | OPTM
		MOVE.W	framelines-DB(A6),D1
		LSL.L	#8,D1
		ADD.L	D1,D5
		.DWO_fdw:
		CMP.L	#32<<8,D5		;a real delay is a few lines | OPTM
		BCS.S	.DWO_fdly
		MOVEQ	#0,D5			;written before the last stop: none | OPTM
		.DWO_fdly:
		MOVE.W	A1,D1
		CMP.W	D5,D1
		BCC.S	.DWO_fmx
		MOVE.W	D5,D1			;max(new, delay) | OPTM
		.DWO_fmx:
		MOVE.W	DMAoffbig-DB(A6),D5		;(cleared at the tick start) | OPTM
		CMP.W	#8128,D5
		BLS.S	.DWO_fbig
		MOVE.W	#8128,D5			; | OPTM
		.DWO_fbig:
		ADD.W	D1,D5			;+ max(new, delay) | OPTM
		CMP.W	#8128,D5			;~36 lines at most, as above | OPTM
		BLS.S	.DWO_fsum
		MOVE.W	#8128,D5			; | OPTM
		.DWO_fsum:
		MOVE.W	D5,D1
		LSR.W	#3,D1
		ADD.W	D1,D5
		LSR.W	#4,D1
		ADD.W	D1,D5			;1.133 * (old + max(new, delay)) | OPTM
		CMP.W	D5,D2
		BCC.S	.DWO_fmax
		MOVE.W	D5,D2			;the longer of the two | OPTM
		.DWO_fmax:
		ADD.W	#OPTM_DMA_WAIT_LINES<<8,D2	; | OPTM
		BRA.W	.DWO_loop
	ENDC

	IFEQ OPTM_DMA_WAIT-1
	IFEQ OPTM_DMA_IRQ
; -------- _DMAWaitLines: wait in rasterlines (CPU-independent) | OPTM --
; Returns once the beam has advanced MORE than OPTM_DMA_WAIT_LINES lines
; since the start position, frame wrap handled with framelines.
; args:	D2.W = start vpos (9 bit), A6 = DB	trashes: D1
_DMAWaitLines:
		.DWL_loop:
		MOVE.L	$dff004,D1		;VPOSR:VHPOSR
		LSR.L	#8,D1
		AND.W	#$1FF,D1			;current vpos (V8-V0)
		SUB.W	D2,D1			;lines since start
		BPL.S	.DWL_nowrap
		ADD.W	framelines-DB(A6),D1	;crossed end of frame
		.DWL_nowrap:
		CMP.W	#OPTM_DMA_WAIT_LINES,D1
		BLS.S	.DWL_loop			;not enough lines yet
		RTS
	ENDC
	ENDC

; -------- _PushLoopVals: write loop ptr/len of started channels | OPTM -
; Callable at the very start of _IntHandler (uses only scratch regs).
; args:	D0.W = channel mask (bits 0-3), A1 = DB	trashes: D0, D1, A0
_PushLoopVals:
		LEA	t03d-DB(A1),A0		;track 0 struct
		LSR.W	#1,D0			;channel 0
		BCC.S	.PLV_s0
		MOVE.L	trk_sampleptr(A0),D1
		BEQ.S	.PLV_s0
		MOVE.L	D1,$dff0a0		;ac_ptr
		MOVE.W	trk_samplelen(A0),$dff0a4	;ac_len
		.PLV_s0:
		LEA	T03SZ(A0),A0
		LSR.W	#1,D0			;channel 1
		BCC.S	.PLV_s1
		MOVE.L	trk_sampleptr(A0),D1
		BEQ.S	.PLV_s1
		MOVE.L	D1,$dff0b0
		MOVE.W	trk_samplelen(A0),$dff0b4
		.PLV_s1:
		LEA	T03SZ(A0),A0
		LSR.W	#1,D0			;channel 2
		BCC.S	.PLV_s2
		MOVE.L	trk_sampleptr(A0),D1
		BEQ.S	.PLV_s2
		MOVE.L	D1,$dff0c0
		MOVE.W	trk_samplelen(A0),$dff0c4
		.PLV_s2:
		LEA	T03SZ(A0),A0
		LSR.W	#1,D0			;channel 3
		BCC.S	.PLV_s3
		MOVE.L	trk_sampleptr(A0),D1
		BEQ.S	.PLV_s3
		MOVE.L	D1,$dff0d0
		MOVE.W	trk_samplelen(A0),$dff0d4
		.PLV_s3:
		RTS
	ENDC

	IFEQ OPTM_DMA_WAIT
	IFNE OPTM_UNROLL_TRACKS
; -------- OPTM: _Wait1line\.pushnewvals inlined per track, \1 = track # --
OPT_PUSHTRK:	MACRO
		LEA	t03d+\1*T03SZ-DB(A6),A5	;this track's struct | OPTM
		LSR.B	#1,D0
		BCC.S	.rpnewv\@
		MOVE.L	trk_sampleptr(A5),D1
		BEQ.S	.rpnewv\@
		MOVEA.L	trk_audioaddr(A5),A0
		MOVE.L	D1,ac_ptr(A0)
		MOVE.W	trk_samplelen(A5),ac_len(A0)
		.rpnewv\@:
		ENDM
	ENDC
	ENDC

	IFNE OPTM_DMA_IRQ*OPTM_DMA_FASTPUSH
; -------- OPTM_DMA_FASTPUSH: loop ptr/len of channel \1 from registers \2
; (ptr) and \3 (len, low word) if its bit is set, as the pushes in _StartDMA.
; D0 = channels left (shifted), A0 = $dff000
OPT_FPUSH:	MACRO
		LSR.B	#1,D0			;channel \1 | OPTM
		BCC.S	.fpu_x\@		;| OPTM
	IFNE SYNTH
		MOVE.L	\2,D1			;loop ptr 0 (synth): no push | OPTM
		BEQ.S	.fpu_x\@		;| OPTM
	ENDC
		MOVE.L	\2,$a0+\1*16(A0)		;ac_ptr | OPTM
		MOVE.W	\3,$a4+\1*16(A0)		;ac_len | OPTM
		.fpu_x\@:
		ENDM
	ENDC

	IFNE OPTM_DMA_FEFAST*OPTM_DMA_FASTEND*OPTM_DMA_QOFF*OPT_OLDPER
OPT_FEFAST	EQU	1		;fast-end wait computed in _StartDMA (see OPTM_DMA_FEFAST) | OPTM
	ELSE
OPT_FEFAST	EQU	0
	ENDC
	IFNE OPTM_DMA_QUICKMAX*OPTM_DMA_IRQ*OPTM_DMA_QOFF*OPTM_DMA_FASTEND
OPT_QMAX	EQU	1		;quick test against 2.25 * 448 + N lines first (see OPTM_DMA_QUICKMAX) | OPTM
	ELSE
OPT_QMAX	EQU	0
	ENDC
	IFNE OPTM_DMA_PUSHMASK*OPTM_DMA_IRQ*OPTM_DMA_FASTPUSH
OPT_PUSHMASK	EQU	1		;latch wait code per channel mask (see OPTM_DMA_PUSHMASK) | OPTM
	ELSE
OPT_PUSHMASK	EQU	0
	ENDC

	IFNE OPT_FEFAST
; -------- OPTM_DMA_FEFAST: longest new period, track \1 (as _DMAWaitOff's
; fast-end loop). D3 = started channels left (shifted), D1 = longest. | OPTM
OPT_FETRK:	MACRO
		LSR.W	#1,D3			;track \1 started? | OPTM
		BCC.S	.fet_n\@		; | OPTM
		CMP.W	t03d+\1*T03SZ+trk_prevper-DB(A6),D1	; | OPTM
		BCC.S	.fet_s\@		; | OPTM
		MOVE.W	t03d+\1*T03SZ+trk_prevper-DB(A6),D1	; | OPTM
		.fet_s\@:
	IFNE SYNTH
		TST.L	t03d+\1*T03SZ+trk_synthptr-DB(A6)	; | OPTM
		BEQ.S	.fet_n\@		; | OPTM
		CMP.W	t03d+\1*T03SZ+trk_newper-DB(A6),D1	; | OPTM
		BCC.S	.fet_n\@		; | OPTM
		MOVE.W	t03d+\1*T03SZ+trk_newper-DB(A6),D1	; | OPTM
	ENDC
		.fet_n\@:
		ENDM
	ENDC

	IFNE OPT_PUSHMASK
; -------- OPTM_DMA_PUSHMASK: the latch wait of _StartDMA for the channel
; mask \1 (1-15): as the code after .SDMA_pmg with the bit tests done at
; assembly time. Same registers as OPTM_DMA_FASTPUSH (loop ptr/len of ch 0
; in A2/D3, 1 A3/D6, 2 A4/D7, 3 A5/A1). A synth note (loop ptr 0) goes
; on in that code from its poll on (D0 = mask, the loads done). | OPTM
OPT_PMV:	MACRO
	IFNE SYNTH
		.pmy\@:
		BRA.W	.SDMA_pmsyn		;a synth note: the general code | OPTM
	ENDC
		.SDMA_pm\1:
	IFNE INSTR_TRACKING
		MOVEQ	#0,D1			; #KONEY# RESET AUDIO LEVELS | OPTM
	IFEQ ((\1)&3)-3
	IFNE OPTM_DB_RELATIVE
		MOVE.L	D1,MED_TRK_0_COUNT+0-DB(A6)	;ch 0 and 1 | OPTM
	ELSE
		MOVE.L	D1,MED_TRK_0_COUNT+0	;ch 0 and 1 | OPTM
	ENDC
	ELSE
	IFNE (\1)&1
	IFNE OPTM_DB_RELATIVE
		MOVE.W	D1,MED_TRK_0_COUNT+0-DB(A6)	; | OPTM
	ELSE
		MOVE.W	D1,MED_TRK_0_COUNT+0	; | OPTM
	ENDC
	ENDC
	IFNE (\1)&2
	IFNE OPTM_DB_RELATIVE
		MOVE.W	D1,MED_TRK_0_COUNT+2-DB(A6)	; | OPTM
	ELSE
		MOVE.W	D1,MED_TRK_0_COUNT+2	; | OPTM
	ENDC
	ENDC
	ENDC
	IFEQ ((\1)&12)-12
	IFNE OPTM_DB_RELATIVE
		MOVE.L	D1,MED_TRK_0_COUNT+4-DB(A6)	;ch 2 and 3 | OPTM
	ELSE
		MOVE.L	D1,MED_TRK_0_COUNT+4	;ch 2 and 3 | OPTM
	ENDC
	ELSE
	IFNE (\1)&4
	IFNE OPTM_DB_RELATIVE
		MOVE.W	D1,MED_TRK_0_COUNT+4-DB(A6)	; | OPTM
	ELSE
		MOVE.W	D1,MED_TRK_0_COUNT+4	; | OPTM
	ENDC
	ENDC
	IFNE (\1)&8
	IFNE OPTM_DB_RELATIVE
		MOVE.W	D1,MED_TRK_0_COUNT+6-DB(A6)	; | OPTM
	ELSE
		MOVE.W	D1,MED_TRK_0_COUNT+6	; | OPTM
	ENDC
	ENDC
	ENDC
	ENDC
	IFNE (\1)&1
		MOVEA.L	t03d+trk_sampleptr-DB(A6),A2	;ch 0 loop ptr | OPTM
		MOVE.W	t03d+trk_samplelen-DB(A6),D3	;loop len | OPTM
	ENDC
	IFNE (\1)&2
		MOVEA.L	t03d+T03SZ+trk_sampleptr-DB(A6),A3	;ch 1 loop ptr | OPTM
		MOVE.W	t03d+T03SZ+trk_samplelen-DB(A6),D6	;loop len | OPTM
	ENDC
	IFNE (\1)&4
		MOVEA.L	t03d+2*T03SZ+trk_sampleptr-DB(A6),A4	;ch 2 loop ptr | OPTM
		MOVE.W	t03d+2*T03SZ+trk_samplelen-DB(A6),D7	;loop len | OPTM
	ENDC
	IFNE (\1)&8
		MOVEA.L	t03d+3*T03SZ+trk_sampleptr-DB(A6),A5	;ch 3 loop ptr | OPTM
		MOVEA.W	t03d+3*T03SZ+trk_samplelen-DB(A6),A1	;loop len | OPTM
	ENDC
	IFNE SYNTH
	IFNE (\1)&1
		MOVE.L	A2,D1			;loop ptr 0 (synth)? | OPTM
		BEQ.S	.pmy\@		; | OPTM
	ENDC
	IFNE (\1)&2
		MOVE.L	A3,D1			;loop ptr 0 (synth)? | OPTM
		BEQ.S	.pmy\@		; | OPTM
	ENDC
	IFNE (\1)&4
		MOVE.L	A4,D1			;loop ptr 0 (synth)? | OPTM
		BEQ.S	.pmy\@		; | OPTM
	ENDC
	IFNE (\1)&8
		MOVE.L	A5,D1			;loop ptr 0 (synth)? | OPTM
		BEQ.S	.pmy\@		; | OPTM
	ENDC
	ENDC
	IFEQ OPTM_DMA_FASTTMO
		MOVEQ	#OPTM_DMA_WAIT_LINES,D5	;timeout after N+1 lines | OPTM
	ELSE
		MOVEQ	#OPTM_DMA_WAIT_LINES-1,D5	;N line changes, then .pmh | OPTM
	ENDC
		.pmw\@:
		MOVE.W	$1e(A0),D1		;INTREQR | OPTM
		AND.W	D4,D1		; | OPTM
		CMP.W	D4,D1		; | OPTM
		BEQ.S	.pmk\@		;all latched (or none) | OPTM
		MOVE.B	6(A0),D1			;beam line | OPTM
		CMP.B	D1,D2		; | OPTM
		BEQ.S	.pmw\@		;same line | OPTM
		MOVE.B	D1,D2			;one more line | OPTM
		DBF	D5,.pmw\@		; | OPTM
	IFNE OPTM_DMA_FASTTMO
		.pmh\@:			;(see .SDMA_irqh) | OPTM
		MOVE.W	$1e(A0),D1		;INTREQR | OPTM
		AND.W	D4,D1		; | OPTM
		CMP.W	D4,D1		; | OPTM
		BEQ.S	.pmk\@		;latched after all | OPTM
		CMP.B	#OPTM_DMA_SLOTEND,7(A0)	;VHPOSR H8-H1 | OPTM
		BCS.S	.pmh\@		;slots of this line not past yet | OPTM
	ENDC
		OR.W	#$8000,D4			;timeout: restore AUDxIP (as after .SDMA_irqh) | OPTM
		MOVE.W	D4,$9c(A0)		; | OPTM
		.pmk\@:
	IFNE (\1)&1
		MOVE.L	A2,$a0(A0)		;ac_ptr | OPTM
		MOVE.W	D3,$a4(A0)		;ac_len | OPTM
	ENDC
	IFNE (\1)&2
		MOVE.L	A3,$b0(A0)		;ac_ptr | OPTM
		MOVE.W	D6,$b4(A0)		;ac_len | OPTM
	ENDC
	IFNE (\1)&4
		MOVE.L	A4,$c0(A0)		;ac_ptr | OPTM
		MOVE.W	D7,$c4(A0)		;ac_len | OPTM
	ENDC
	IFNE (\1)&8
		MOVE.L	A5,$d0(A0)		;ac_ptr | OPTM
		MOVE.W	A1,$d4(A0)		;ac_len | OPTM
	ENDC
		RTS		; | OPTM
		ENDM
	ENDC

; -------- AUDIO DMA ROUTINE ---------------------------------------------
_StartDMA:	;This small routine turns on audio DMA
		MOVE.W	DMAonmsk-DB(A6),D0		;DMAonmsk contains the mask of
	IFEQ OPTM_DMA_WAIT
	IFEQ OPTM_UNROLL_TRACKS
		BEQ.S	.SDMA_noDMAon		;the channels that must be turned on
	ENDC
	IFNE OPTM_UNROLL_TRACKS
		BEQ.W	.SDMA_noDMAon		;inlined pushnewvals made it longer | OPTM
	ENDC
	ENDC
	IFNE OPTM_DMA_WAIT
	IFEQ OPTM_DMA_IRQ|OPTM_DMA_QOFF
		BEQ.S	.SDMA_noDMAon		;the channels that must be turned on
	ELSE
		BNE.S	.SDMA_on			;the channels that must be turned on
	IFEQ OPTM_DMA_IRQ
		SF	DMAoffpend-DB(A6)		;drop a stale stop time | OPTM
	ENDC
		RTS				;(code too long for BEQ.S) | OPTM
		.SDMA_on:				;(IRQ: _IntHandler enters here) | OPTM
	ENDC
	ENDC
	IFEQ OPTM_DMA_IRQ			;(else done while Paula latches) | OPTM
	IFNE INSTR_TRACKING
	IFEQ OPTM_DB_RELATIVE
		LEA	MED_TRK_0_COUNT,A4		; #KONEY# RESET AUDIO LEVELS
	ENDC
	IFNE OPTM_DB_RELATIVE
		LEA	MED_TRK_0_COUNT-DB(A6),A4	; #KONEY# RESET AUDIO LEVELS | OPTM
	ENDC
		BTST	#$0,D0
		BEQ.S	.noCh0
		MOVE.W	#$0,(A4)
		.noCh0:
		BTST	#$1,D0
		BEQ.S	.noCh1
		MOVE.W	#$0,2(A4)
		.noCh1:
		BTST	#$2,D0
		BEQ.S	.noCh2
		MOVE.W	#$0,4(A4)
		.noCh2:
		BTST	#$3,D0
		BEQ.S	.noCh3
		MOVE.W	#$0,6(A4)
		.noCh3:
	ENDC
	ENDC
	IFEQ OPTM_DMA_WAIT
		BSET	#15,D0			;DMAF_SETCLR: set these bits in DMAcon
		MOVEQ	#80,D1
	; The following line makes the playroutine one scanline slower. If your
	; song works well without the following instruction, you can LEAve it out.
	IFNE SYNTH
		ADD.W	D1,D1			;sometimes double wait time is required
	ENDC
		BSR.S	_Wait1line
		MOVE.W	D0,$dff096		;do that!!!
		MOVEQ	#80,D1
		BSR.S	_Wait1line
	IFEQ OPTM_UNROLL_TRACKS
		LEA	trackdataptrs-DB(A6),A1
		BSR.S	_Wait1line\.pushnewvals
		BSR.S	_Wait1line\.pushnewvals
		BSR.S	_Wait1line\.pushnewvals
		BRA.S	_Wait1line\.pushnewvals
	ENDC
	IFNE OPTM_UNROLL_TRACKS
		OPT_PUSHTRK	0			;pushnewvals inlined, 4 tracks | OPTM
		OPT_PUSHTRK	1
		OPT_PUSHTRK	2
		OPT_PUSHTRK	3
	ENDC
	ENDC
	IFNE OPTM_DMA_WAIT
	; -------- OPTM: wait from the DMA stop, overlapped with processing
	IFNE OPTM_DMA_IRQ
		LEA	$dff000,A0		;custom base | OPTM
	ENDC
	IFEQ OPTM_DMA_IRQ
		TST.B	DMAoffpend-DB(A6)		;any channel stopped? | OPTM
		BEQ.S	.SDMA_nowait1
		SF	DMAoffpend-DB(A6)
	ELSE
		MOVE.W	DMAoffmsk-DB(A6),D4		;channels stopped this tick | OPTM
		BEQ.S	.SDMA_nowait1		;(D4.W = 0) | OPTM
	ENDC
		MOVEQ	#0,D2
		MOVE.W	DMAoffper-DB(A6),D2		;longest period stopped | OPTM
	IFEQ OPTM_DMA_FASTEND
		CLR.W	DMAoffper-DB(A6)
	ENDC
	IFNE OPTM_DMA_QOFF
	; -------- OPTM: quick test, off long enough already? (see _DMAWaitOff)
	; Low 17 bits of now-stamp = lines*256 + hpos diff when no frame wrap
	; (a frame wrap gives >= 199*256 PAL, 249*256 NTSC). Only for periods up
	; to 448 (2 lines): their 1st byte is over before the new period is
	; written, so the old one is enough. Else the exact wait. | OPTM
		CMP.W	#448,D2
	IFEQ OPT_FEFAST
		BHI.S	.SDMA_offslow		;low note | OPTM
	ELSE
		BHI.S	.SDMA_fetr		;low note fast-ended: see OPTM_DMA_FEFAST | OPTM
	ENDC
	IFNE OPTM_DMA_IRQ
		MOVE.L	4(A0),D1			;VPOSR:VHPOSR now | OPTM
	ELSE
		MOVE.L	$dff004,D1		;VPOSR:VHPOSR now | OPTM
	ENDC
		SUB.L	DMAoffpos-DB(A6),D1		;- at last stop | OPTM
	IFNE OPT_QMAX
	; -------- OPTM_DMA_QUICKMAX: off long enough for any period up to 448?
	; Only the low words count (V7-V0, H8-H1: a torn read changes V8 only):
	; low word of now - stop = real time R (mod 256 lines), or R - 313 lines
	; (263 NTSC) mod 256 lines if a frame ended since the stop: <= R, or
	; >= R + 199 lines (> the range) if R < 57 (7) lines. So in the range
	; [W, W + 194 lines), W = 2.25 * 448 + N lines >= the wait: R >= W.
	; Else .SDMA_qmw (a frame end since the stop?), then as before. | OPTM
		SUB.W	#1008+(OPTM_DMA_WAIT_LINES<<8),D1	;- 2.25 * 448 + N lines | OPTM
		CMP.W	#(198-OPTM_DMA_WAIT_LINES-4)<<8,D1	; | OPTM
		BCS.S	.SDMA_nowait1		;off long enough | OPTM
		BRA.W	.SDMA_qmw		;(out of line: ~3% of the ticks) | OPTM
		.SDMA_qmb:
	ENDC
		BTST	#16,D1
		BNE.S	.SDMA_offslow		;>= 256 lines or wrapped | OPTM
		MOVE.W	D2,D5
		LSR.W	#2,D5
		ADD.W	D2,D5
		ADD.W	D2,D5			;2.25 * period | OPTM
		ADD.W	#OPTM_DMA_WAIT_LINES<<8,D5	; | OPTM
		SUB.W	D5,D1
		CMP.W	#(198-OPTM_DMA_WAIT_LINES-4)<<8,D1	; | OPTM
		BCS.S	.SDMA_nowait1		;off long enough | OPTM
	IFNE OPTM_OFFWAIT_FAST|OPT_OLDPER
		ADD.W	D5,D1			;now - stop again | OPTM
	ENDC
	IFNE OPT_OLDPER
		BCS.W	.SDMA_qold		;carry: not off long enough yet, no frame end (out of line) | OPTM
	ENDC
	IFNE OPTM_OFFWAIT_FAST
	; -------- OPTM_OFFWAIT_FAST: not long enough, or did the frame end since
	; the stop? Then the time since the stop as _DMAWaitOff computes it, the
	; same test (old period only) | OPTM
		AND.L	#$1FFFF,D1		;V8-V0, H8-H1 | OPTM
		CMP.L	#198<<8,D1	; | OPTM
		BCS.S	.SDMA_offslow		;no frame wrap: wait | OPTM
		MOVEQ	#0,D3	; | OPTM
		MOVE.W	framelines-DB(A6),D3	; | OPTM
		LSL.L	#8,D3	; | OPTM
		ADD.L	D3,D1			;crossed end of frame | OPTM
		AND.L	#$1FFFF,D1		;lines*256 + hpos diff since the stop | OPTM
		CMP.W	D5,D1	; | OPTM
		BCC.S	.SDMA_nowait1		;off long enough | OPTM
	ENDC
	IFNE OPT_OLDPER
		BRA.S	.SDMA_dwo			;frame end crossed: as before | OPTM
	ENDC
	IFNE OPT_FEFAST
		.SDMA_fetr:
		BRA.W	.SDMA_fes			;(out of BHI.S range) | OPTM
	ENDC
		.SDMA_offslow:
	ENDC
	IFNE OPT_OLDPER
		TST.W	D4		; | OPTM
		BMI.W	.SDMA_oldper		;stamped: maybe the old period only | OPTM
		.SDMA_dwo:
	ENDC
		BSR.W	_DMAWaitOff			;D2 = longest old period | OPTM
		.SDMA_nowait1:
		MOVE.W	D0,D3
	IFEQ OPT_QMAX
		BSET	#15,D3			;DMAF_SETCLR | OPTM
	ELSE
		OR.W	#$8000,D3		;DMAF_SETCLR (2 cycles less) | OPTM
	ENDC
	IFEQ OPTM_DMA_IRQ
		MOVE.W	D3,$dff096		;do that!!! (D0 = plain mask)
	ENDC
	IFEQ OPTM_DMA_WAIT-1
	IFEQ OPTM_DMA_IRQ
		MOVE.L	$dff004,D2		;wait from DMA on | OPTM
		LSR.L	#8,D2
		AND.W	#$1FF,D2
		BSR.W	_DMAWaitLines
	ELSE
	; -------- OPTM: wait until Paula has latched AUDxLC/LEN: it raises the
	; channel's AUDx bit in INTREQ when it has copied them (any INTENA).
	; Only channels stopped AND started here latch (synth->synth keeps
	; playing, no loop vals). Timeout = the fixed wait of _DMAWaitLines
	; (N+1 line changes), e.g. if an audio int. handler clears the bits.
		AND.W	D0,D4			;stopped AND started | OPTM
		LSL.W	#7,D4			;-> INTREQ AUD0-3 bits 7-10 | OPTM
	; Clear the requests AFTER DMA on: a loop end still pending in Paula
	; when the channel went idle is raised at DMA on, BEFORE AUDxLC is
	; copied. Keep the beam read between the two writes: on fast CPUs the
	; clear would come too early. If it comes late and clears the request
	; for the copy too, the timeout below is still correct.
		MOVE.W	D3,$96(A0)		;do that!!! DMA on | OPTM
		MOVE.B	6(A0),D2			;VHPOSR V7-V0 at DMA on | OPTM
		MOVE.W	D4,$9c(A0)		;clear their int. requests | OPTM
	IFNE OPT_PUSHMASK
	; -------- OPTM_DMA_PUSHMASK: straight code for the started channels | OPTM
		ADD.W	D3,D3			;mask * 2 (D3 = mask | $8000) | OPTM
	IFGT MAX_NUMTRACKS-4
		AND.W	#30,D3			;channels 0-3 (bits of tracks >= 4: as below) | OPTM
	ENDC
		MOVE.W	.SDMA_pmt(PC,D3.W),D1	; | OPTM
		JMP	.SDMA_pmt(PC,D1.W)	; | OPTM
		.SDMA_pmt:
		DC.W	.SDMA_pmg-.SDMA_pmt,.SDMA_pm1-.SDMA_pmt,.SDMA_pm2-.SDMA_pmt,.SDMA_pm3-.SDMA_pmt	; | OPTM
		DC.W	.SDMA_pm4-.SDMA_pmt,.SDMA_pm5-.SDMA_pmt,.SDMA_pm6-.SDMA_pmt,.SDMA_pm7-.SDMA_pmt	; | OPTM
		DC.W	.SDMA_pm8-.SDMA_pmt,.SDMA_pm9-.SDMA_pmt,.SDMA_pm10-.SDMA_pmt,.SDMA_pm11-.SDMA_pmt	; | OPTM
		DC.W	.SDMA_pm12-.SDMA_pmt,.SDMA_pm13-.SDMA_pmt,.SDMA_pm14-.SDMA_pmt,.SDMA_pm15-.SDMA_pmt	; | OPTM
		OPT_PMV	1		; | OPTM
		OPT_PMV	2		; | OPTM
		OPT_PMV	3		; | OPTM
		OPT_PMV	4		; | OPTM
		OPT_PMV	5		; | OPTM
		OPT_PMV	6		; | OPTM
		OPT_PMV	7		; | OPTM
		OPT_PMV	8		; | OPTM
		OPT_PMV	9		; | OPTM
		OPT_PMV	10		; | OPTM
		OPT_PMV	11		; | OPTM
		OPT_PMV	12		; | OPTM
		OPT_PMV	13		; | OPTM
		OPT_PMV	14		; | OPTM
		OPT_PMV	15		; | OPTM
		.SDMA_pmg:			;(no channel 0-3) | OPTM
	ENDC
	; -------- OPTM: work done while Paula latches
	IFNE INSTR_TRACKING
	IFEQ OPTM_DB_RELATIVE
		LEA	MED_TRK_0_COUNT,A4		; #KONEY# RESET AUDIO LEVELS | OPTM
	ELSE
		LEA	MED_TRK_0_COUNT-DB(A6),A4	; #KONEY# RESET AUDIO LEVELS | OPTM
	ENDC
		BTST	#$0,D0
		BEQ.S	.SDMA_c0
		MOVE.W	#$0,(A4)
		.SDMA_c0:
		BTST	#$1,D0
		BEQ.S	.SDMA_c1
		MOVE.W	#$0,2(A4)
		.SDMA_c1:
		BTST	#$2,D0
		BEQ.S	.SDMA_c2
		MOVE.W	#$0,4(A4)
		.SDMA_c2:
		BTST	#$3,D0
		BEQ.S	.SDMA_c3
		MOVE.W	#$0,6(A4)
		.SDMA_c3:
	ENDC
		LEA	t03d-DB(A6),A1		;track 0 struct | OPTM
	IFNE OPTM_DMA_FASTPUSH
	; -------- OPTM_DMA_FASTPUSH: load the loop vals of the 4 channels while
	; Paula latches (started or not: no tests, the poll waits anyway), so
	; that after the poll only the writes are left. A1 = track 0 struct.
		MOVEA.L	trk_sampleptr(A1),A2	;ch 0 | OPTM
		MOVE.W	trk_samplelen(A1),D3		;| OPTM
		MOVEA.L	trk_sampleptr+T03SZ(A1),A3	;ch 1 | OPTM
		MOVE.W	trk_samplelen+T03SZ(A1),D6		;| OPTM
		MOVEA.L	trk_sampleptr+2*T03SZ(A1),A4	;ch 2 | OPTM
		MOVE.W	trk_samplelen+2*T03SZ(A1),D7		;| OPTM
		MOVEA.L	trk_sampleptr+3*T03SZ(A1),A5	;ch 3 | OPTM
		MOVEA.W	trk_samplelen+3*T03SZ(A1),A1	;(only its low word is used) | OPTM
	ENDC
	IFNE OPT_PUSHMASK
		.SDMA_pmsyn:			;(OPTM_DMA_PUSHMASK: a synth note) | OPTM
	ENDC
	IFEQ OPTM_DMA_FASTTMO
		MOVEQ	#OPTM_DMA_WAIT_LINES,D5	;timeout after N+1 lines | OPTM
	ELSE
		MOVEQ	#OPTM_DMA_WAIT_LINES-1,D5	;N line changes, then see below | OPTM
	ENDC
		.SDMA_irqw:
		MOVE.W	$1e(A0),D1		;INTREQR | OPTM
		AND.W	D4,D1
		CMP.W	D4,D1
		BEQ.S	.SDMA_irqok		;all latched (or none) | OPTM
		MOVE.B	6(A0),D1			;beam line | OPTM
		CMP.B	D1,D2
		BEQ.S	.SDMA_irqw		;same line | OPTM
		MOVE.B	D1,D2			;one more line | OPTM
		DBF	D5,.SDMA_irqw		;timeout | OPTM
	IFNE OPTM_DMA_FASTTMO
	; -------- OPTM_DMA_FASTTMO: Paula copies at the channel's first audio
	; DMA slot after DMA on (hpos $0D-$13, colour clocks), so one line change
	; after the line read at DMA on and with the beam past those slots, the
	; copy is done if it ever comes (the clear erased its request, or the
	; channel was not idle). The timeout ends there instead of at the next
	; line change: ~0.8 line less. N > 1: N line changes, then the same. | OPTM
		.SDMA_irqh:
		MOVE.W	$1e(A0),D1		;INTREQR | OPTM
		AND.W	D4,D1		;| OPTM
		CMP.W	D4,D1		;| OPTM
		BEQ.S	.SDMA_irqok		;latched after all | OPTM
		CMP.B	#OPTM_DMA_SLOTEND,7(A0)	;VHPOSR H8-H1 | OPTM
		BCS.S	.SDMA_irqh		;slots of this line not past yet | OPTM
	ENDC
	; timeout: no latch seen (e.g. channel not idle at DMA on). Set the
	; cleared requests again so AUDxIP is as without the clear: else the
	; next DMA stop of that channel plays one more word (manual mode).
		OR.W	#$8000,D4			;SETCLR | OPTM
		MOVE.W	D4,$9c(A0)		;restore AUDxIP | OPTM
		.SDMA_irqok:
	IFNE OPTM_DMA_FASTPUSH
	; -------- OPTM_DMA_FASTPUSH: the loop vals from the registers, the same
	; writes in the same order as without. The loop ptr of a started channel
	; is never 0 with SYNTH=0 (_PlayNote sets it: sample + repeat or
	; _chipzero; only synth notes clear it). | OPTM
		CMP.B	#$F,D0		;| OPTM
		BNE.S	.SDMA_fpg			;not all 4 started | OPTM
	IFNE SYNTH
		MOVE.L	A2,D1			;a synth note (loop ptr 0)? | OPTM
		BEQ.S	.SDMA_fpg		;| OPTM
		MOVE.L	A3,D1		;| OPTM
		BEQ.S	.SDMA_fpg		;| OPTM
		MOVE.L	A4,D1		;| OPTM
		BEQ.S	.SDMA_fpg		;| OPTM
		MOVE.L	A5,D1		;| OPTM
		BEQ.S	.SDMA_fpg		;| OPTM
	ENDC
		MOVE.L	A2,$a0(A0)		;ac_ptr | OPTM
		MOVE.W	D3,$a4(A0)		;ac_len | OPTM
		MOVE.L	A3,$b0(A0)		;| OPTM
		MOVE.W	D6,$b4(A0)		;| OPTM
		MOVE.L	A4,$c0(A0)		;| OPTM
		MOVE.W	D7,$c4(A0)		;| OPTM
		MOVE.L	A5,$d0(A0)		;| OPTM
		MOVE.W	A1,$d4(A0)		;| OPTM
		RTS		;| OPTM
		.SDMA_fpg:
		OPT_FPUSH	0,A2,D3		;| OPTM
		OPT_FPUSH	1,A3,D6		;| OPTM
		OPT_FPUSH	2,A4,D7		;| OPTM
		OPT_FPUSH	3,A5,A1		;| OPTM
		RTS		;| OPTM
	ELSE
	; -------- OPTM: _PushLoopVals inlined, custom base in A0
		LSR.W	#1,D0			;channel 0 | OPTM
		BCC.S	.SDMA_p0
		MOVE.L	trk_sampleptr(A1),D1
		BEQ.S	.SDMA_p0
		MOVE.L	D1,$a0(A0)		;ac_ptr
		MOVE.W	trk_samplelen(A1),$a4(A0)	;ac_len
		.SDMA_p0:
		LSR.W	#1,D0			;channel 1 | OPTM
		BCC.S	.SDMA_p1
		MOVE.L	trk_sampleptr+T03SZ(A1),D1
		BEQ.S	.SDMA_p1
		MOVE.L	D1,$b0(A0)
		MOVE.W	trk_samplelen+T03SZ(A1),$b4(A0)
		.SDMA_p1:
		LSR.W	#1,D0			;channel 2 | OPTM
		BCC.S	.SDMA_p2
		MOVE.L	trk_sampleptr+2*T03SZ(A1),D1
		BEQ.S	.SDMA_p2
		MOVE.L	D1,$c0(A0)
		MOVE.W	trk_samplelen+2*T03SZ(A1),$c4(A0)
		.SDMA_p2:
		LSR.W	#1,D0			;channel 3 | OPTM
		BCC.S	.SDMA_p3
		MOVE.L	trk_sampleptr+3*T03SZ(A1),D1
		BEQ.S	.SDMA_p3
		MOVE.L	D1,$d0(A0)
		MOVE.W	trk_samplelen+3*T03SZ(A1),$d4(A0)
		.SDMA_p3:
		RTS
	ENDC
	IFNE OPT_QMAX
	; -------- OPTM_DMA_QUICKMAX: a frame end since the stop, R = low word L
	; - B, B = (512 - frame lines) lines, when R < frame lines - 256 lines:
	; L >= B and L - B >= W tell R >= W (in the other cases R >= L). L - B
	; from L + frame lines * 256 (mod 2^16, carry if L >= B): no word
	; overflow of B + W (NTSC with N >= 4, PAL N >= 54). Else as before. | OPTM
		.SDMA_qmw:
		ADD.W	#1008+(OPTM_DMA_WAIT_LINES<<8),D1	;L | OPTM
		MOVE.W	framelines-DB(A6),D5	; | OPTM
		LSL.W	#8,D5		;2^16 - B | OPTM
		ADD.W	D1,D5		;L - B, carry if L >= B | OPTM
		BCC.S	.SDMA_qmx		;L < B: not that case | OPTM
		CMP.W	#1008+(OPTM_DMA_WAIT_LINES<<8),D5	;R >= W? | OPTM
		BCC.W	.SDMA_nowait1		;off long enough | OPTM
		.SDMA_qmx:
		BRA.W	.SDMA_qmb		;as before | OPTM
	ENDC
	IFNE OPT_OLDPER
	; -------- OPTM_DMA_OLDPER: DMAfxpos (valid if D4 bit 15) = beam just
	; before DoFX's period writes. A channel stopped while playing a byte
	; of period P (<= old period + 59 of the deepest vibrato, >= 124 for
	; Paula) plays it to its end, then one more byte with the period it
	; finds in AUDxPER. If the new one came after the end of that byte, it
	; is the old period, so 2.25 * old period + N lines is enough (as the
	; quick test assumes), for any period. Real time >= 227/256 of a beam
	; difference - 26 colour clocks, so writes - last stop >= 1.125 * old
	; period + 116 (beam units) is enough. Else _DMAWaitOff, as before. | OPTM
	; -------- OPTM_DMA_OLDPER: not off long enough yet. If DoFX's period
	; writes came late enough after the stop (+ 104 is
	; enough up to period 2760), the old period is enough: wait for it
	; here, not in _DMAWaitOff (which also counts the new periods). | OPTM
	; (from the quick test: P <= 448, no frame end) | OPTM
		.SDMA_qold:
		TST.W	D4		; | OPTM
		BPL.W	.SDMA_dwo			;no stamp after the stops | OPTM
		CMP.W	#124,D2		; | OPTM
		BCS.W	.SDMA_dwo			;not a Paula period | OPTM
		MOVEQ	#0,D3		; | OPTM
		MOVE.W	D5,D3		; | OPTM
		LSR.W	#1,D3		; | OPTM
		SUB.W	#OPTM_DMA_WAIT_LINES*128-104,D3	;1.125 * period + 104 | OPTM
		MOVE.L	DMAfxpos-DB(A6),D1		; | OPTM
		SUB.L	DMAoffpos-DB(A6),D1	;writes - last stop | OPTM
		SUB.L	D3,D1		; | OPTM
		SWAP	D1		; | OPTM
		TST.W	D1		; | OPTM
		BNE.W	.SDMA_dwo			;too early (or frame end crossed) | OPTM
		MOVE.W	D5,D3			;2.25 * old period + N lines | OPTM
		.SDMA_qpoll:
		MOVE.L	4(A0),D1			;VPOSR:VHPOSR now | OPTM
		SUB.L	DMAoffpos-DB(A6),D1		;- at last stop | OPTM
		CMP.L	D3,D1		; | OPTM
		BCS.S	.SDMA_qpoll		;not yet (a frame end gives D1 >= 2^16) | OPTM
		SWAP	D1		; | OPTM
		TST.W	D1		; | OPTM
		BEQ.W	.SDMA_nowait1		;off long enough | OPTM
		BRA.S	.SDMA_owait		;frame end crossed while polling | OPTM
		.SDMA_oldper:			;(D4 bit 15 set) | OPTM
	IFEQ OPTM_DMA_FASTEND
		CMP.W	#4095,D2		; | OPTM
		BHI.S	.SDMA_odwo			;wild period: as before | OPTM
	ELSE
		CMP.W	#448,D2		; | OPTM
		BHI.S	.SDMA_odwo			;fast-ended low note: as before | OPTM
	ENDC
		CMP.W	#124,D2		; | OPTM
		BCS.S	.SDMA_odwo			;not a Paula period | OPTM
		MOVEQ	#0,D3		; | OPTM
		MOVE.W	D2,D3		; | OPTM
		LSR.W	#3,D3		; | OPTM
		ADD.W	D2,D3		; | OPTM
		ADD.W	#116,D3			;1.125 * period + 116 | OPTM
		MOVE.L	DMAfxpos-DB(A6),D1		; | OPTM
		SUB.L	DMAoffpos-DB(A6),D1	;writes - last stop | OPTM
		SUB.L	D3,D1		; | OPTM
		SWAP	D1		; | OPTM
		TST.W	D1		; | OPTM
		BNE.S	.SDMA_odwo			;too early (or frame end crossed) | OPTM
		.SDMA_owait:
		BSR.W	_DMAWaitOff\.DWO_max	;wait 2.25 * old period + N lines | OPTM
		BRA.W	.SDMA_nowait1		; | OPTM
		.SDMA_odwo:
		BSR.W	_DMAWaitOff			;as before | OPTM
		BRA.W	.SDMA_nowait1		; | OPTM
	ENDC
	IFNE OPT_FEFAST
	; -------- OPTM_DMA_FEFAST: a low note was fast-ended (D2.L = 449), D0 =
	; started channels, D4 = DMAoffmsk. A channel stopped on a byte of
	; period P (<= old + 59 of vibrato) plays it to its end, then its 2nd
	; byte at the period AUDxPER has then: 124, the old one (the 124 came
	; after the 1st byte: <= its delay), or a new one only if written before.
	; A beam difference D is a real time >= 227/256 * D - 26 colour clocks:
	; D >= 1.125 * old + 122 >= 1.128 * (old + 85) (old <= 8000) is past
	; such a 1st byte. So with DoFX's stamp (D4 bit 15) that late after the
	; last stop (>= 627, > the 620 of OPTM_DMA_OLDPER for the other stopped
	; channels: <= 448, 2.25 * 449) no new period counts: wait max(1.133 *
	; (old + max(124, delay)), 1010) + N lines. Else _DMAWaitOff's fast-end
	; wait, the same computation (D1 = new, D2 = 449, D6 = delay, D7 = old). | OPTM
		.SDMA_fes:
	; delay of the 124 write: low words (V7-V0, H8-H1; a torn read changes
	; V8 only) as at .SDMA_fpoll: < 32 lines = the real delay, or (frame
	; end in between) a longer one; else as _DMAWaitOff, out of line. | OPTM
		MOVE.W	DMAfepos+2-DB(A6),D6	; | OPTM
		SUB.W	DMAoffpos+2-DB(A6),D6	;delay of the last 124 write | OPTM
		CMP.W	#32<<8,D6		; | OPTM
		BCC.W	.SDMA_fedx		;else as _DMAWaitOff (out of line) | OPTM
		.SDMA_fed0:			;D6.W = delay of the 124 write | OPTM
		MOVE.W	DMAoffbig-DB(A6),D7		;longest fast-ended old period | OPTM
	IFNE OPT_OLDPER
		TST.W	D4		; | OPTM
		BPL.S	.SDMA_fen		;no stamp after the stops | OPTM
		CMP.W	#8000,D7		; | OPTM
		BHI.S	.SDMA_fen		;(see above) | OPTM
		MOVE.W	D7,D3		; | OPTM
		LSR.W	#3,D3		; | OPTM
		ADD.W	D7,D3		; | OPTM
		ADD.W	#122,D3		; | OPTM
		EXT.L	D3			;1.125 * old + 122 >= 1.128 * (old + 85) | OPTM
		MOVE.L	DMAfxpos-DB(A6),D5		; | OPTM
		SUB.L	DMAoffpos-DB(A6),D5		;writes - last stop | OPTM
		SUB.L	D3,D5		; | OPTM
		SWAP	D5		; | OPTM
		TST.W	D5		; | OPTM
		BNE.S	.SDMA_fen		;too early (or frame end crossed): as before | OPTM
		MOVEQ	#124,D1		; | OPTM
		CMP.W	D6,D1		; | OPTM
		BCC.S	.SDMA_fes0		; | OPTM
		MOVE.W	D6,D1			;max(124, delay) | OPTM
		.SDMA_fes0:
		ADD.W	D7,D1			;old + max(124, delay) | OPTM
		CMP.W	#8128,D1		;~36 lines at most, as _DMAWaitOff | OPTM
		BLS.S	.SDMA_fes1		; | OPTM
		MOVE.W	#8128,D1		; | OPTM
		.SDMA_fes1:
		MOVE.W	D1,D5		; | OPTM
		LSR.W	#3,D5		; | OPTM
		ADD.W	D5,D1		; | OPTM
		LSR.W	#4,D5		; | OPTM
		ADD.W	D5,D1			;1.133 * (old + max(124, delay)) | OPTM
		CMP.W	#1010,D1		;2.25 * 449: the other stopped channels | OPTM
		BCC.S	.SDMA_few		; | OPTM
		MOVE.W	#1010,D1		; | OPTM
	ELSE
		BRA.S	.SDMA_fen		; | OPTM
	ENDC
		.SDMA_few:
		ADD.W	#OPTM_DMA_WAIT_LINES<<8,D1	; | OPTM
		MOVE.W	D1,D2			;the wait W (<= 9216 + N lines) | OPTM
	; Mostly over by now: low word of now - stop in [W, 199 lines) tells
	; real time >= W (see OPTM_DMA_QUICKMAX), else the loop. | OPTM
		MOVE.W	6(A0),D1			;VHPOSR now | OPTM
		SUB.W	DMAoffpos+2-DB(A6),D1	;- at last stop | OPTM
		SUB.W	D2,D1			;- W | OPTM
		CMP.W	#(199<<8)-9216-(OPTM_DMA_WAIT_LINES<<8),D1	; | OPTM
		BCS.W	.SDMA_nowait1		;off long enough | OPTM
		BRA.W	.SDMA_fpoll		;not yet | OPTM
		.SDMA_fen:			;the new periods count | OPTM
		CMP.W	#8128,D7		; | OPTM
		BLS.S	.SDMA_fe8		; | OPTM
		MOVE.W	#8128,D7		;as _DMAWaitOff | OPTM
		.SDMA_fe8:
		MOVEQ	#124,D1			;longest new period, at least 124 | OPTM
		MOVE.W	D0,D3		; | OPTM
		OPT_FETRK	0		; | OPTM
		OPT_FETRK	1		; | OPTM
		OPT_FETRK	2		; | OPTM
		OPT_FETRK	3		; | OPTM
	IFGT MAX_NUMTRACKS-4
	; MAX_NUMTRACKS > 4: DMAonmsk bits of tracks >= 4, as _DMAWaitOff | OPTM
		TST.W	D3		; | OPTM
		BEQ.S	.SDMA_fet4		; | OPTM
		LEA	t03d+4*T03SZ-DB(A6),A1	; | OPTM
		.SDMA_fetl:
		LSR.W	#1,D3		; | OPTM
		BCC.S	.SDMA_fetn		; | OPTM
		CMP.W	trk_prevper(A1),D1	; | OPTM
		BCC.S	.SDMA_fets		; | OPTM
		MOVE.W	trk_prevper(A1),D1	; | OPTM
		.SDMA_fets:
	IFNE SYNTH
		TST.L	trk_synthptr(A1)	; | OPTM
		BEQ.S	.SDMA_fetn		; | OPTM
		CMP.W	trk_newper(A1),D1	; | OPTM
		BCC.S	.SDMA_fetn		; | OPTM
		MOVE.W	trk_newper(A1),D1	; | OPTM
	ENDC
		.SDMA_fetn:
		LEA	T03SZ(A1),A1		; | OPTM
		TST.W	D3		; | OPTM
		BNE.S	.SDMA_fetl		; | OPTM
		.SDMA_fet4:
	ENDC
		CMP.W	#4095,D1		; | OPTM
		BLS.S	.SDMA_fen0		; | OPTM
		MOVE.W	#4095,D1		; | OPTM
		.SDMA_fen0:
		CMP.W	D1,D2		; | OPTM
		BCC.S	.SDMA_fen1		; | OPTM
		MOVE.W	D1,D2			;max(449, new) | OPTM
		.SDMA_fen1:
		MOVE.W	D2,D5		; | OPTM
		LSR.W	#2,D5		; | OPTM
		ADD.W	D2,D2		; | OPTM
		ADD.W	D5,D2			;2.25 * max(449, new) | OPTM
		CMP.W	D6,D1		; | OPTM
		BCC.S	.SDMA_fen2		; | OPTM
		MOVE.W	D6,D1			;max(new, delay) | OPTM
		.SDMA_fen2:
		ADD.W	D7,D1			;old + max(new, delay) | OPTM
		CMP.W	#8128,D1		;~36 lines at most, as _DMAWaitOff | OPTM
		BLS.S	.SDMA_fen3		; | OPTM
		MOVE.W	#8128,D1		; | OPTM
		.SDMA_fen3:
		MOVE.W	D1,D5		; | OPTM
		LSR.W	#3,D5		; | OPTM
		ADD.W	D5,D1		; | OPTM
		LSR.W	#4,D5		; | OPTM
		ADD.W	D5,D1			;1.133 * (old + max(new, delay)) | OPTM
		CMP.W	D2,D1		; | OPTM
		BCC.W	.SDMA_few		; | OPTM
		MOVE.W	D2,D1			;the longer of the two | OPTM
		BRA.W	.SDMA_few		; | OPTM
		.SDMA_fpoll:
		MOVE.L	4(A0),D1			;VPOSR:VHPOSR now | OPTM
		SUB.L	DMAoffpos-DB(A6),D1		;- at last stop | OPTM
		CMP.L	D2,D1		; | OPTM
		BCS.S	.SDMA_fpoll		;not yet (a frame end gives D1 >= 2^16) | OPTM
		SWAP	D1		; | OPTM
		TST.W	D1		; | OPTM
		BEQ.W	.SDMA_nowait1		;off long enough | OPTM
		BSR.W	_DMAWaitOff\.DWO_loop	;frame end crossed: wait D2 there | OPTM
		BRA.W	.SDMA_nowait1		; | OPTM
	; delay of the 124 write: not 0-31 lines in the same frame. As
	; _DMAWaitOff: low 17 bits, + 1 frame if they borrow, >= 32 lines = 0. | OPTM
		.SDMA_fedx:
		MOVE.L	#$1FFFF,D6		; | OPTM
		AND.L	DMAfepos-DB(A6),D6		; | OPTM
		MOVE.L	#$1FFFF,D1		; | OPTM
		AND.L	DMAoffpos-DB(A6),D1		; | OPTM
		SUB.L	D1,D6		; | OPTM
		BCC.S	.SDMA_fedw		; | OPTM
		MOVEQ	#0,D1		; | OPTM
		MOVE.W	framelines-DB(A6),D1	; | OPTM
		LSL.L	#8,D1		; | OPTM
		ADD.L	D1,D6			;crossed end of frame | OPTM
		.SDMA_fedw:
		CMP.L	#32<<8,D6		; | OPTM
		BCS.W	.SDMA_fed0		; | OPTM
		MOVEQ	#0,D6			;written before the last stop: none | OPTM
		BRA.W	.SDMA_fed0		; | OPTM
	ENDC
	ENDC
	IFEQ OPTM_DMA_IRQ
		MOVEA.L	A6,A1
		BRA.W	_PushLoopVals		;D0 = mask, A1 = DB | OPTM
	ENDC
	ENDC
	IFEQ OPTM_DMA_WAIT-2
		OR.W	D0,DMApending-DB(A6)	;push at next _IntHandler | OPTM
		RTS
	ENDC
	ENDC
		.SDMA_noDMAon:
	IFNE OPTM_DMA_WAIT
	IFEQ OPTM_DMA_IRQ
		SF	DMAoffpend-DB(A6)		;drop a stale stop time | OPTM
	ENDC
	ENDC
		RTS

_SetTempo:
	IFNE CIAB
		MOVE.L	_module-DB(A6),D1
		BEQ.S	.ST_x
		MOVE.L	D1,A0
		MOVEA.L	mmd_songinfo(A0),A0
		BTST	#5,msng_flags2(A0)
		BNE.S	.ST_bpm
		CMP.W	#10,D0			;If tempo <= 10, use SoundTracker tempo
		BHI.S	.calctempo
		SUBQ.B	#1,D0
		ADD.W	D0,D0
		MOVE.W	.Sttempo+2(PC,D0.W),D1
		BRA.S	.pushtempo
		.calctempo:	
		MOVE.L	timerdiv-DB(A6),D1
		DIVU	D0,D1
		.pushtempo:
		MOVEA.L	craddr+4-DB(A6),A0
		MOVE.B	D1,(A0)			;AND set the CIA timer
		LSR.W	#8,D1
		MOVEA.L	craddr+8-DB(A6),A0
		MOVE.B	D1,(A0)
	ENDC
		.ST_x:	RTS			; vv-- These values are the SoundTracker tempos (approx.)
		.Sttempo:	
		DC.W	$0f00
	IFNE CIAB
		DC.W	2417,4833,7250,9666,12083,14500,16916,19332,21436,24163
		.ST_bpm:	
		MOVE.B	msng_flags2(A0),D1
		AND.W	#$1F,D1
		ADDQ.B	#1,D1
		MULU	D1,D0
		MOVE.L	bpmdiv-DB(A6),D1
	IFNE OPTM_BPM_TIMER
	; -------- OPTM: 1 int per tick instead of 4 (3 of them did nothing).
	; The 4x longer period fits the 16 bit timer if tempo*LPB >= 110.
		CMP.W	#110,D0
		BLO.S	.ST_bpmslow
		ADD.L	D1,D1
		ADD.L	D1,D1
		ST	bpmcounter-DB(A6)		;< 0: every int is a tick | OPTM
		BRA.S	.ST_bpmdiv
		.ST_bpmslow:			;too slow: 4 ints per tick as before
		TST.B	bpmcounter-DB(A6)
		BPL.S	.ST_bpmdiv		;already counting | OPTM
		MOVE.B	#4,bpmcounter-DB(A6)
		.ST_bpmdiv:
	ENDC
		DIVU	D0,D1
		BRA.S	.pushtempo
	ENDC

; *************************************************************************
; *************************************************************************
; ***********	P U B L I C   F U N C T I O N S	***************
; *************************************************************************
; *************************************************************************

	IFEQ EASY
		XDEF	_InitModule,_PlayModule
		XDEF	_InitPlayer,_RemPlayer,_StopPlayer
		XDEF	_ContModule
	ENDC

	IFNE OPTM_NOTE_TABLE
; *************************************************************************
; ClearNoteTable() -- invalidate all notetab entries (preserves all regs)
; Called by _InitModule BEFORE the flags table changes, so a note played
; meanwhile by the interrupt never uses stale values. | OPTM
; *************************************************************************
ClearNoteTable:
		MOVE.L	A0,-(SP)
		MOVE.L	D0,-(SP)
		MOVE.L	D1,-(SP)
		LEA	notetab,A0
		MOVEQ	#3,D1			;guard 3 - A3 is never 0, 1 or | OPTM
		MOVEQ	#63-1,D0			;$80000000, also for A3 = 0 | OPTM
		.cnt_loop:
		MOVE.L	D1,(A0)
		LEA	16(A0),A0
		DBF	D0,.cnt_loop
		MOVE.L	(SP)+,D1
		MOVE.L	(SP)+,D0
		MOVEA.L	(SP)+,A0
		RTS

; *************************************************************************
; BuildNoteTable(A0 = module to play) -- precalculate notes (preserves regs)
; Called by _PlayModule once _module is 0 (no interrupt plays meanwhile),
; after _InitModule has set flags. For each instrument i < numsamples the
; 16 byte entry holds what _PlayNote computes for a note of it (Amiga
; channel, output device 0, sample offset 0):
;	+0  L guard: song + 8*i (= trk_previnstra) for a sample, +1 for a
;	      hybrid (waveform 0 is the sample), ^ $80000000 for a synth
;	+4  L ac_ptr	+8 W ac_len	+10 L trk_sampleptr	+14 W trk_samplelen
;	(+4..+15 unused for a synth)
; Guard 3 (stereo, multi-octave, no sample...): normal code. | OPTM
; *************************************************************************
BuildNoteTable:
		MOVEM.L	D0-D7/A0-A4,-(SP)
		BSR.S	ClearNoteTable
		MOVEA.L	mmd_songinfo(A0),A3		;instr data of instr 0
		MOVE.L	mmd_smplarr(A0),D0
		BEQ.W	.bnt_exit			;no samples
		MOVEA.L	D0,A2
		LEA	notetab,A1
		LEA	flags,A4
		MOVEQ	#0,D7
		MOVE.B	msng_numsamples(A3),D7
		CMP.W	#63,D7
		BLS.S	.bnt_num
		MOVEQ	#63,D7
		.bnt_num:
		SUBQ.W	#1,D7
		BMI.W	.bnt_exit
		.bnt_loop:
		MOVE.L	(A2)+,D0			;instrument address
		BEQ.W	.bnt_skip
		MOVEA.L	D0,A0
		MOVE.L	A3,D6			;guard
		MOVE.W	4(A0),D1			;type
		BPL.S	.bnt_smp
	IFNE SYNTH
		CMP.W	#-1,D1			;SYNTHETIC??
		BEQ.S	.bnt_synth
		CMP.W	#-2,D1			;HYBRID??
		BNE.W	.bnt_skip			;other: normal code
		MOVE.L	278(A0),D0		;waveform 0 = the sample
		BEQ.W	.bnt_skip
		MOVEA.L	D0,A0
		ADDQ.L	#1,D6			;guard + 1 = hybrid
		MOVE.W	4(A0),D1			;type of the waveform
	ENDC
	IFEQ SYNTH
		BRA.S	.bnt_skip			;as _PlayNote: normal code
	ENDC
		.bnt_smp:
		BTST	#5,D1
		BNE.S	.bnt_skip			;stereo: normal code
	IFNE IFFMOCT
		AND.W	#$F,D1
		BNE.S	.bnt_skip			;multi-octave: normal code
	ENDC
		; -------- same arithmetic as _PlayNote, sample offset 0
		MOVE.L	A0,D0
		ADDQ.L	#6,D0			;skip hdr
		MOVE.L	(A0),D1			;length
		ADD.L	D0,D1			;sample end pointer
		MOVEQ	#0,D2
		MOVE.W	inst_repeat(A3),D2
		MOVEQ	#0,D3
		MOVE.W	inst_replen(A3),D3
		ADD.L	D2,D2
		ADD.L	D0,D2			;rep. start pointer
		CMP.W	#1,D3
		BHI.S	.bnt_replen2
		MOVEQ	#0,D3			;no repeat
		BRA.S	.bnt_cont
		.bnt_replen2:
		ADD.L	D3,D3
		ADD.L	D2,D3			;rep. end pointer
		.bnt_cont:
		MOVE.L	D6,(A1)+			;guard
		MOVE.L	D0,(A1)+			;ac_ptr
		BTST	#0,(A4)			;test flags.SSFLG_LOOP
		BNE.S	.bnt_repeat
		SUB.L	D0,D1
		LSR.L	#1,D1
		MOVE.W	D1,(A1)+			;ac_len
		MOVE.L	#_chipzero,(A1)+		;pointer of zero word
		MOVE.W	#1,(A1)+			;length: 1 word
		BRA.S	.bnt_next
		.bnt_repeat:
		MOVE.L	D3,D1
		SUB.L	D0,D1
		LSR.L	#1,D1
		MOVE.W	D1,(A1)+			;ac_len
		MOVE.L	D2,(A1)+			;trk_sampleptr
		SUB.L	D2,D3
		LSR.L	#1,D3
		MOVE.W	D3,(A1)+			;trk_samplelen
		BRA.S	.bnt_next
	IFNE SYNTH
		.bnt_synth:
		BCHG	#31,D6			;guard ^ $80000000 = synth
		MOVE.L	D6,(A1)			;nothing else needed
	ENDC
		.bnt_skip:
		LEA	16(A1),A1			;guard stays 3
		.bnt_next:
		ADDQ.L	#8,A3			;next instrument...
		ADDQ.L	#1,A4
		DBF	D7,.bnt_loop
		.bnt_exit:
		MOVEM.L	(SP)+,D0-D7/A0-A4
		RTS
	ENDC

; *************************************************************************
; InitModule(A0 = module) -- extract expansion data etc.. from V3.xx module
; *************************************************************************
_InitModule:
	IFNE OPTM_NOTE_TABLE
		BSR.W	ClearNoteTable		;before flags change | OPTM
	ENDC
		MOVEM.L	A2-A3/D2,-(SP)
		MOVE.L	A0,-(SP)
	IFNE RELVOL
		MOVEA.L	mmd_songinfo(A0),A1		;MMD0song
		MOVE.B	msng_mastervol(A1),D0	;D0 = mastervol
		EXT.W	D0
		LEA	trackdataptrs,A2
		CMP.B	#'2',3(A0)		;MMD2?
		BNE.S	.IM_mmD01
		MOVE.W	msng_numtracks(A1),D1
		CMP.W	#MAX_NUMTRACKS,D1		;no struct for the others
		BLS.S	.IM_trkok
		MOVEQ	#MAX_NUMTRACKS,D1
		.IM_trkok:
		SUBQ.W	#1,D1
		MOVEA.L	msng_trkvoltbl(A1),A1
		BRA.S	.IM_loop0
		.IM_mmD01:
		LEA	msng_trkvol(A1),A1		;A1 = trkvol
		MOVEQ	#MAX_MMD1_TRACKS-1,D1
		.IM_loop0:
		MOVE.B	(A1)+,D2			;get vol...
		EXT.W	D2
		MOVE.L	(A2)+,A3			;pointer to track data
		MULU	D0,D2			;mastervol * trackvol
		LSR.W	#4,D2
		MOVE.W	D2,trk_trackvol(A3)
		DBF	D1,.IM_loop0
	IFNE FASTDOFX*OPTM_VOL_TABLE
	; -------- OPTM_VOL_TABLE: volume table of tracks 0-3, from trk_trackvol
	; entry v = low byte of ((v * trackvol) & $FFFF) >> 8, = MULU + LSR.W #8
		LEA	voltab,A1
		LEA	t03d,A2
		.IM_vtrk:
		MOVEQ	#0,D2
		MOVE.W	trk_trackvol(A2),D2
		LSL.L	#8,D2			;trackvol << 8 | OPTM
		MOVEQ	#0,D0			;(v * trackvol) << 8 | OPTM
		MOVEQ	#127,D1
		.IM_vvol:
		SWAP	D0
		MOVE.B	D0,(A1)+			;bits 8-15 of v * trackvol | OPTM
		SWAP	D0
		ADD.L	D2,D0
		DBF	D1,.IM_vvol
		LEA	T03SZ(A2),A2
		CMPA.L	#voltab+4*128,A1
		BNE.S	.IM_vtrk
	ENDC
	ENDC
	IFNE SYNTH
		LEA	trackdataptrs,A2
		MOVEQ	#3,D1
		.IM_loop1:
		MOVE.L	(A2)+,A3
		CLR.L	trk_synthptr(A3)
		CLR.B	trk_synthtype(A3)
		DBF	D1,.IM_loop1
	ENDC
		LEA	holdvals,A2
		MOVEA.L	A0,A3
		MOVE.L	mmd_expdata(A0),D0		;expdata...
		BEQ.W	.IM_CLRhlddec
		MOVE.L	D0,A1
		MOVE.L	4(A1),D0			;exp_smp
		BEQ.S	.IM_CLRhlddec		;again.. nothing
		MOVE.L	D0,A0			;InstrExt...
		MOVE.W	8(A1),D2			;# of entries
		BEQ.S	.IM_CLRhlddec
		BEQ.W	.IM_CLRhlddec
		SUBQ.W	#1,D2			;-1 (for DBF)
		MOVE.W	10(A1),D0			;entry size
		MOVEA.L	mmd_songinfo(A3),A3		;MMD0song
		.IM_loop2:
		CLR.B	2*63(A2)			;cLEAr finetune
		CMP.W	#3,D0
		BLE.S	.IM_noftune
		MOVE.B	3(A0),126(A2)		;InstrExt.finetune -> finetune
		.IM_noftune:
		CLR.B	3*63(A2)			;cLEAr flags
		CMP.W	#6,D0
		BLT.S	.IM_noflags
		MOVE.B	5(A0),3*63(A2)		;InstrExt.flags -> flags
		BRA.S	.IM_gotflags
		.IM_noflags:
		CMP.W	#1,inst_replen(A3)
		BLS.S	.IM_gotflags
		BSET	#0,3*63(A2)
		.IM_gotflags:
		CLR.B	6*63(A2)			;Initally OUTPUT_STD
		CMP.W	#9,D0
		BLT.S	.IM_noopdev
		MOVE.B	8(A0),6*63(A2)		;get InstrExt.output_device
		.IM_noopdev:
		MOVE.B	1(A0),63(A2)		;InstrExt.decay -> decay
		MOVE.B	(A0),(A2)+		;InstrExt.hold -> holdvals
		ADDA.W	D0,A0			;ptr to next InstrExt
		ADDQ.L	#8,A3			;next instrument...
		DBF	D2,.IM_loop2
		BRA.S	.IM_exit
		.IM_CLRhlddec:
		MOVE.W	#3*63-1,D0		;no InstrExt => cLEAr holdvals/decays
		.IM_loop3:
		CLR.W	(A2)+			;..AND finetunes/flags/ext_psets
		DBF	D0,.IM_loop3
		MOVEA.L	(SP),A0
		; -------- For (very old) MMDs, with no InstrExt, set flags/SSFLG_LOOP,
		; -------- also copy inst_midipreset to ext_midipsets.
		MOVEA.L	mmd_songinfo(A0),A3
		LEA	flags,A2
		MOVEQ	#62,D0
		.IM_loop4:
		CMP.W	#1,inst_replen(A3)
		BLS.S	.IM_noreptflg
		BSET	#0,(A2)
		.IM_noreptflg:
		ADDQ.L	#1,A2
		ADDQ.L	#8,A3			;next inst
		DBF	D0,.IM_loop4
		.IM_exit:
	IFNE OPTM_RDTRK_FAST
	; -------- OPTM: pack hold/decay/finetune/output dev of each instrument
		LEA	holdvals,A2
		LEA	irec,A3
		MOVEQ	#62,D0
		.IM_loop5:
	IFNE HOLD
		MOVE.B	(A2),(A3)+		;hold | OPTM
		MOVE.B	63(A2),(A3)+		;decay | OPTM
	ENDC
	IFEQ HOLD
		CLR.B	(A3)+			;not used: trk_inithold stays 0 | OPTM
		CLR.B	(A3)+			;not used: trk_initdecay stays 0 | OPTM
	ENDC
	IFEQ OPT_STRANS
		CLR.B	(A3)+			;(transpose: read from the song) | OPTM
	ELSE
		ADDQ.L	#1,A3			;transpose: set by _PlayModule | OPTM
	ENDC
		MOVE.B	2*63(A2),(A3)+		;finetune | OPTM
		MOVE.B	6*63(A2),(A3)+		;output device | OPTM
		CLR.B	(A3)+
		CLR.W	(A3)+
		ADDQ.L	#1,A2
		DBF	D0,.IM_loop5
	ENDC
		ADDQ.L	#4,SP
		MOVEM.L	(SP)+,A2-A3/D2
		RTS

; *************************************************************************
; InitPlayer() -- allocate interrupt, audio, serial port etc...
; *************************************************************************
_InitPlayer:
		BSR.W	_AudioInit
		TST.L	D0
		BNE.S	.IP_error
		RTS
		.IP_error:
		BSR.S	_RemPlayer
		MOVEQ	#-1,D0
		RTS

; *************************************************************************
; RemPlayer() -- free interrupt, audio, serial port etc..
; *************************************************************************
_RemPlayer:
		MOVE.B	_timeropen,D0
		BEQ.S	.RP_notimer		;timer is not ours
		BSR.S	_StopPlayer
		.RP_notimer:
		BSR.W	_AudioRem
		RTS

; *************************************************************************
; StopPlayer() -- stop the music
; *************************************************************************
_StopPlayer:
		LEA	DB,A1
		MOVE.B	_timeropen-DB(A1),D0
		BEQ.S	.SP_end			;res. alloc fail.
	IFNE CIAB
		MOVEA.L	craddr-DB(A1),A0
		BCLR	#0,(A0)			;stop timer
	ENDC
		MOVE.L	_module-DB(A1),D0
		BEQ.S	.SP_nomod
		MOVE.L	D0,A0
		CLR.W	mmd_pstate(A0)
		CLR.L	_module-DB(A1)
		.SP_nomod:
		BRA.W	SoundOff
		.SP_end:	RTS

_ContModule:
		TST.B	_timeropen
		BEQ.S	_StopPlayer\.SP_end
		MOVEA.L	craddr,A1
		BCLR	#0,(A1)
		MOVE.L	A0,-(SP)
		BSR.W	SoundOff
		MOVE.L	(SP)+,A0
		MOVEQ	#0,D0
		BRA.S	_PlayModule\.contpoint

; *************************************************************************
; PlayModule(A0 = module)  -- initialize & play it!
; *************************************************************************
_PlayModule:
		ST	D0
		.contpoint:
		MOVEM.L	A0/D0,-(SP)
		BSR	_InitModule
		MOVEM.L	(SP)+,A0/D0
		MOVE.L	A6,-(SP)
		LEA	DB,A6
	IFNE OPTM_CACHE_ROW_PTRS
		MOVE.L	#-1,fxcache_key-DB(A6)	;invalidate cache | OPTM
	ENDC
	IFNE FASTDOFX
		ST	dofx_dirty-DB(A6)		;recheck DoFX fast path | OPTM
	ENDC
	IFNE OPTM_DMA_WAIT
		MOVE.W	#313,framelines-DB(A6)	;PAL | OPTM
		BTST	#4,$dff004		;VPOSR bit 12: NTSC agnus?
		BEQ.S	.PM_pal
		MOVE.W	#263,framelines-DB(A6)	;NTSC | OPTM
		.PM_pal:
		CLR.W	DMApending-DB(A6)		;no stale loop vals | OPTM
		CLR.W	DMAoffper-DB(A6)		;no stale stop | OPTM
	IFNE OPTM_DMA_FASTEND
		CLR.W	DMAoffbig-DB(A6)		; | OPTM
	ENDC
	IFEQ OPTM_DMA_IRQ
		SF	DMAoffpend-DB(A6)
	ELSE
		CLR.W	DMAoffmsk-DB(A6)		; | OPTM
	ENDC
	ENDC
		TST.B	_timeropen-DB(A6)
		BEQ	.PM_end			;resource allocation failure
		MOVE.L	A0,D1
		BEQ	.PM_end			;module failure
	IFNE CIAB
		MOVEA.L	craddr-DB(A6),A1
		BCLR	#0,(A1)			;stop timer...
	ENDC
		CLR.L	_module-DB(A6)
		MOVE.W	_modnum,D1
		BEQ.S	.PM_modfound
		.PM_nextmod:
		TST.L	mmd_expdata(A0)
		BEQ.S	.PM_modfound
		MOVE.L	mmd_expdata(A0),A1
		TST.L	(A1)
		BEQ.S	.PM_modfound		;no more modules here!
		MOVE.L	(A1),A0
		SUBQ.W	#1,D1
		BGT.S	.PM_nextmod
		.PM_modfound:
		CMP.B	#'T',3(A0)
		BNE.S	.PM_nomodT
		MOVE.B	#'0',3(A0)		;change MCNT to MCN0
		.PM_nomodT:
	IFNE OPTM_NOTE_TABLE
		BSR.W	BuildNoteTable		;A0 = module, _module = 0 | OPTM
	ENDC
		MOVEA.L	mmd_songinfo(A0),A1		;song
	IFNE OPT_STRANS
	; -------- OPTM_IREC_STRANS: instrument transposes of this module in irec
		MOVE.L	A2,-(SP)
		LEA	irec+2-DB(A6),A2		;transpose byte of record 0 | OPTM
		MOVEQ	#62,D1
		.PM_strans:
		MOVE.B	inst_strans(A1),(A2)	;(A1 moved on below) | OPTM
		ADDQ.L	#8,A1			;next instrument | OPTM
		ADDQ.L	#8,A2
		DBF	D1,.PM_strans
		MOVE.L	(SP)+,A2
		MOVEA.L	mmd_songinfo(A0),A1		;song again | OPTM
	ENDC
		MOVE.B	msng_tempo2(A1),mmd_counter(A0) ;init counter
		BTST	#0,msng_flags(A1)
		BNE.S	.PM_filon
		BSET	#1,$bfe001
		BRA.S	.PM_filset
		.PM_filon:
		BCLR	#1,$bfe001
		.PM_filset:
		TST.B	D0
		BEQ.S	.PM_noclr
		CLR.L	mmd_pline(A0)
		CLR.L	rptline-DB(A6)
		CLR.W	blkdelay-DB(A6)
		; ---------- Set 'pblock' AND 'pseq' to correct values...
		.PM_noclr:
		CMP.B	#'2',3(A0)
		BNE.S	.PM_oldpbset
		MOVE.W	mmd_psecnum(A0),D1
		MOVE.L	A2,-(SP)			;need extra register
		MOVEA.L	msng_sections(A1),A2
		ADD.W	D1,D1
		MOVE.W	0(A2,D1.W),D1		;get sequence number
		ADD.W	D1,D1
		ADD.W	D1,D1
		MOVE.W	D1,mmd_pseq(A0)
		MOVEA.L	msng_pseqs(A1),A2
		MOVEA.L	0(A2,D1.W),A2		;PlaySeQ...
		MOVE.W	mmd_pseqnum(A0),D1
		ADD.W	D1,D1
		MOVE.W	42(A2,D1.W),D1		;AND the correct block..
		MOVE.L	(SP)+,A2
		BRA.S	.PM_setblk
		.PM_oldpbset:
		MOVE.W	mmd_pseqnum(A0),D1
		ADD.W	#msng_playseq,D1
		MOVE.B	0(A1,D1.W),D1		;get first playseq entry
		EXT.W	D1
		.PM_setblk:
		MOVE.W	D1,mmd_pblock(A0)
		MOVE.W	#-1,mmd_pstate(A0)
	IFNE OPTM_ROW_CURSOR
		MOVEQ	#-1,D1			;(player stopped, _module = 0 here) | OPTM
		MOVE.L	D1,rc_key-DB(A6)		;forget the prepared row | OPTM
		MOVE.L	D1,rc_key2-DB(A6)
		CLR.L	dims_blk-DB(A6)		;and the stored dims (new module) | OPTM
	ENDC
	IFNE OPT_PREP
		SF	rc_prep-DB(A6)		;(GetNoteDataAddr on the 1st row) | OPTM
	ENDC
		MOVE.L	A0,_module-DB(A6)
		BTST	#5,msng_flags2(A1)		;BPM?
		SEQ	bpmcounter-DB(A6)
	IFNE CIAB
		MOVE.W	msng_deftempo(A1),D0	;get default tempo
		MOVEA.L	craddr-DB(A6),A1
		BSR.W	_SetTempo			;set default tempo
		BSET	#0,(A1)			;start timer => PLAY!!
	ENDC
		.PM_end:
		MOVE.L	(SP)+,A6
		RTS

; *************************************************************************
_AudioInit:
		MOVEM.L	A4/A6/D2-D3,-(SP)
		LEA	DB,A4
		MOVEQ	#0,D2
		MOVEA.L	4.W,A6
		;+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+ alloc signal bit
	IFNE AUDDEV
		MOVEQ	#1,D2
		MOVEQ	#-1,D0
		JSR	-$14a(A6)			;AllocSignal()
		TST.B	D0
		BMI.W	.initerr
		MOVE.B	D0,sigbitnum-DB(A4)
		;+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+ prepare IORequest
		LEA	allocport-DB(A4),A1
		MOVE.B	D0,15(A1)			;set mp_SigBit
		MOVE.L	A1,-(SP)
		SUBa.L	A1,A1
		JSR	-$126(A6)			;FindTask(0)
		MOVE.L	(SP)+,A1
		MOVE.L	D0,16(A1)			;set mp_SigTask
		LEA	reqlist-DB(A4),A0
		MOVE.L	A0,(A0)			;NEWLIST begins...
		ADDQ.L	#4,(A0)
		CLR.L	4(A0)
		MOVE.L	A0,8(A0)			;NEWLIST ends...
		;+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+ open audio.device
		MOVEQ	#2,D2
		LEA	allocreq-DB(A4),A1
		LEA	audiodevname-DB(A4),A0
		MOVEQ	#0,D0
		MOVEQ	#0,D1
		MOVEA.L	4.W,A6
		JSR	-$1bc(A6)			;OpenDevice()
		TST.B	D0
		BNE.W	.initerr
		ST	audiodevopen-DB(A4)
		;+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+ open cia resource
		MOVEQ	#3,D2
	ENDC
	IFNE CIAB
		CMP.B	#50,$212(A6)		;ExecBase->VBlankFrequency
		BEQ.S	.init_pal
		MOVE.L	#474326,timerdiv-DB(A4)	;Assume that CIA freq is 715 909 Hz
		MOVE.L	#3579545/2,bpmdiv-DB(A4)
		.init_pal:
		MOVEQ	#0,D3
		LEA	cianame-DB(A4),A1
		MOVE.B	#'a',3(A1)
		.open_ciares:
		MOVEQ	#0,D0
		MOVEA.L	4.W,A6
		JSR	-$1f2(A6)			;OpenResource()
		MOVE.L	D0,_ciaresource
		BEQ.S	.try_CIAB
		MOVEQ	#4,D2
		MOVE.L	D0,A6
		LEA	timerinterrupt-DB(A4),A1
		MOVEQ	#0,D0			;Timer A
		JSR	-$6(A6)			;AddICRVector()
		TST.L	D0
		BEQ.S	.got_timer
		ADDQ.L	#4,D3			;ADD base ADDr index
		LEA	timerinterrupt-DB(A4),A1
		MOVEQ	#1,D0			;Timer B
		JSR	-$6(A6)			;AddICRVector()
		TST.L	D0
		BEQ.S	.got_timer
		.try_CIAB:
		LEA	cianame-DB(A4),A1
		CMP.B	#'a',3(A1)
		BNE.S	.initerr
		ADDQ.B	#1,3(A1)
		MOVEQ	#8,D3			;CIAB base ADDr index = 8
		BRA.W	.open_ciares
		;+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+ attach interrupt
		.got_timer:
		LEA	craddr+8-DB(A4),A6
		MOVE.L	.cia_addr(PC,D3.W),D0
		MOVE.L	D0,(A6)
		SUB.W	#$100,D0
		MOVE.L	D0,-(A6)
		MOVEQ	#2,D3			;assume timer B
		BTST	#9,D0			;timer A or B ?
		BNE.S	.got_timerB
		SUBQ.B	#1,D3			;not timer B -> SUBtract 1
		ADD.W	#$100,D0			;calc offset to timer contROL reg
		.got_timerB:
		ADD.W	#$900,D0
		MOVE.L	D0,-(A6)
		MOVE.L	D0,A0			;get ContROL Register
		AND.B	#%10000000,(A0)		;cLEAr CtrlReg bits 0 - 6
		MOVE.B	D3,_timeropen-DB(A4)	;D3: 1 = TimerA 2 = TimerB
	ENDC
	IFNE VBLANK
		MOVEQ	#5,D0			;INTB_VERTB
		LEA	timerinterrupt-DB(A4),A1
		JSR	-$a8(A6)			;AddIntServer
		ST	_timeropen-DB(A4)
	ENDC
		MOVEQ	#0,D0
		.initret:
		MOVEM.L	(SP)+,A4/A6/D2-D3
		RTS
		.initerr:
		MOVE.L	D2,D0
		BRA.S	.initret
		.cia_addr:
		DC.L	$BFE501,$BFE701,$BFD500,$BFD700

_AudioRem:
		MOVEM.L	A5-A6,-(SP)
		LEA	DB,A5
		MOVEQ	#0,D0
		MOVE.B	_timeropen,D0
		BEQ.S	.rem1
	;+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+ reMOVE interrupt
		CLR.B	_timeropen
	IFNE CIAB
		MOVE.L	_ciaresource,A6
		LEA	timerinterrupt-DB(A5),A1
		SUBQ.B	#1,D0
		JSR	-$c(A6)			;RemICRVector
	ENDC
	IFNE VBLANK
		MOVEA.L	4.W,A6
		LEA	timerinterrupt(PC),A1
		MOVEQ	#5,D0
		JSR	-$ae(A6)			;RemIntServer
	ENDC
		.rem1:
	IFNE AUDDEV
		MOVEA.L	4.W,A6
		TST.B	audiodevopen-DB(A5)
		BEQ.S	.rem2
		MOVE.W	#$000f,$dff096		;stop audio DMA
	;+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+ close audio.device
		LEA	allocreq-DB(A5),A1
		JSR	-$1c2(A6)			;CloseDevice()
		CLR.B	audiodevopen-DB(A5)
		.rem2:
		MOVEQ	#0,D0
		MOVE.B	sigbitnum-DB(A5),D0
		BMI.S	.rem3
	;+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+=+ free signal bit
		JSR	-$150(A6)			;FreeSignal()
		ST	sigbitnum-DB(A5)
		.rem3:
	ENDC
		MOVEM.L	(SP)+,A5-A6
		RTS

	;DATA:
DB:		;Data base pointer
	IFNE OPTM_NOTE_TABLE
notetab:				;see BuildNoteTable, must be at DB | OPTM
		REPT	63
		DC.L	3,0,0,0		;guard 3 = normal code until built | OPTM
		ENDR
	ENDC
miscresbase:	DC.L 0
timerdiv:		DC.L 470000
	IFNE AUDDEV
audiodevopen:	DC.B 0
sigbitnum:	DC.B -1
	ENDC
		EVEN
_module:		DC.L 0
DMAonmsk:		DC.W 0 ;\_May not be
	IFNE OPTM_DMA_IRQ
DMAoffmsk:	DC.W 0		;channels stopped this tick, after DMAonmsk | OPTM
	ENDC
	IFNE OPT_NB_ON
DMAprestop:	DC.B 0		;OPTM_NOTE_BATCH: stopped already, for _PlayNote | OPTM
		EVEN
	ENDC
	IFNE CIAB
_ciaresource:	DC.L 0
	ENDC
craddr:		DC.L 0
		DC.L 0		;tloADDr
		DC.L 0		;thiADDr

timerinterrupt:	DC.W 0,0,0,0,0
		DC.L timerintname,DB
		DC.L _IntHandler
	IFNE AUDDEV
allocport:	DC.L 0,0		;succ, pred
		DC.B 4,0		;NT_MSGPORT
		DC.L 0		;name
		DC.B 0,0		;flags = PA_SIGNAL
		DC.L 0		;task
reqlist:		DC.L 0,0,0	;list head, tail AND tailpred
		DC.B 5,0
allocreq:		DC.L 0,0
		DC.B 0,127	;NT_UNKNOWN, use maximum priority (127)
		DC.L 0,allocport	;name, replyport
		DC.W 68		;length
		DC.L 0		;io_Device
		DC.L 0		;io_Unit
		DC.W 0		;io_CommAND
		DC.B 0,0		;io_Flags, io_ErROR
		DC.W 0		;ioa_AllocKey
		DC.L _SetTempo\.Sttempo	;ioa_Data
		DC.L 1		;ioa_Length
		DC.W 0,0,0	;ioa_Period, Volume, Cycles
		DC.W 0,0,0,0,0,0,0,0,0,0 ;ioa_WriteMsg
audiodevname:	DC.B 'audio.device',0
	ENDC
	IFNE CIAB
cianame:		DC.B 'ciax.resource',0
	ENDC
_timeropen:	DC.B 0
timerintname:	DC.B 'OMEDTimerInterrupt',0
		EVEN
; TRACK-data structures (see definitions at the end of this file)
t03d:		DS.B TAAOFFS
		DC.L $dff0A0
		DS.B TTMPVOLOFFS-(TAAOFFS+4)
		DC.B $ff
t03de:		DS.B T03SZ-(t03de-t03d)
		DS.B TAAOFFS
		DC.L $dff0b0
		DS.B TTMPVOLOFFS-(TAAOFFS+4)
		DC.B $ff
		DS.B T03SZ-(t03de-t03d)
		DS.B TAAOFFS
		DC.L $dff0c0
		DS.B TTMPVOLOFFS-(TAAOFFS+4)
		DC.B $ff
		DS.B T03SZ-(t03de-t03d)
		DS.B TAAOFFS
		DC.L $dff0D0
		DS.B TTMPVOLOFFS-(TAAOFFS+4)
		DC.B $ff
		DS.B T03SZ-(t03de-t03d)
t463d:		DS.B (MAX_NUMTRACKS-4)*T415SZ
trackdataptrs:	DC.L t03d,t03d+T03SZ,t03d+2*T03SZ,t03d+3*T03SZ
; Build pointer table. This works on Devpac assembler, other assemblers
; may need modifications.
TRKCOUNT		SET 0
		REPT (MAX_NUMTRACKS-4)
		DC.L t463d+TRKCOUNT
TRKCOUNT		SET TRKCOUNT+T415SZ
		ENDR
; MODIFICATION FOR ASM-PRO
;	DC.L t463d+0
nextblock:	DC.B 0 ;\ DON'T SEPARATE
nxtnoclrln:	DC.B 0 ;/
	IFNE OPT_ADVF
nextblockline:	DC.W 0		;after nextblock: one TST.L for the 3 | OPTM
	ENDC
numtracks:	DC.W 0 ;\ DON'T SEPARATE
numlines:		DC.W 0 ;/
numpages:		DC.W 0
playtracks:	DC.W 0		;min(numtracks, MAX_NUMTRACKS): tracks to play
	IFEQ OPT_ADVF
nextblockline:	DC.W 0
	ENDC
rptline:		DC.W 0 ;\ DON'T SEPARATE
rptcounter:	DC.W 0 ;/
blkdelay:		DC.W 0		;block delay (PT PatternDelay)
bpmcounter:	DC.W 0
bpmdiv:		DC.L 3546895/2
fxplineblk:	DC.L 0		;for reading effects
	IFNE OPTM_CACHE_ROW_PTRS
fxcache_key:	DC.L -1		;block:line of cached cmd ptr | OPTM
FXCACHE_PAGES	EQU 4		;page 0 + 3 extra pages | OPTM
	IFNE OPT_RFP1
	IFLT FXCACHE_PAGES-2
	FAIL	"OPTM_ROW_PAGE1 fills DoFX cache entry 1"	; | OPTM
	ENDC
	ENDC
fxcache_ptr:	DS.L FXCACHE_PAGES	;cached cmd pointer of each page | OPTM
fxcache_top:	DC.W 0		;highest page valid in fxcache_ptr | OPTM
	IFEQ OPTM_ROW_CURSOR
rowptr:		DC.L 0		;address of current row, track 0 | OPTM
	ENDC
fxcache_adv:	DC.W 4		;cached track advance | OPTM
	ENDC
	IFNE OPTM_ROW_CURSOR
rowptr:		DC.L 0		;address of current row, track 0 | OPTM
rc_key:		DC.L -1		;block:line of the row in rowptr, same block | OPTM
rc_key2:		DC.L -1		;block:line of the row in rowptr, new block | OPTM
rc_blk:		DC.L 0		;block address for rc_key2 | OPTM
dims_blk:		DC.L 0		;block whose dims are in numtracks.. | OPTM
rowstride:	DC.L 0		;numtracks*4 of dims_blk | OPTM
pagetbl:		DC.L 0		;page table of dims_blk (numpages > 0) | OPTM
	ENDC
	IFNE OPT_PREP
rc_prep:		DC.B 0		;set: RowPrep before the next row tick | OPTM
		EVEN
	ENDC
	IFNE OPTM_DMA_WAIT
DMAoffpos:	DC.L 0		;VPOSR:VHPOSR at last DMA stop | OPTM
DMAoffper:	DC.W 0		;longest period of the channels stopped | OPTM
	IFNE OPTM_DMA_FASTEND
DMAoffbig:	DC.W 0		;longest of them above 448 (fast-ended) | OPTM
DMAfepos:	DC.L 0		;VPOSR:VHPOSR after the last AUDxPER = 124 write | OPTM
	ENDC
framelines:	DC.W 313		;lines per frame (313 PAL/263 NTSC)
DMApending:	DC.W 0		;mode 2: channels to push loop vals
DMAoffpend:	DC.B 0		;set when DMAoffpos is valid
		EVEN
	IFNE OPT_OLDPER
DMAfxpos:		DC.L 0		;VPOSR:VHPOSR before DoFX's period writes | OPTM
	ENDC
	ENDC
	IFNE FASTDOFX
dofx_dirty:	DC.B -1		;DoFX fast path must recheck its conditions | OPTM
	IFNE OPT_FXLIVE
fxlive:		DC.B -1		;bit n: page n has work after tick 0, $FF: all | OPTM
	ENDC
	IFNE OPT_HMASK
hfmask:		DC.B -1		;bit n: track n held or faded at the last full test | OPTM
	ENDC
		EVEN
	ENDC
	IFNE FASTDOFX*RELVOL*OPTM_VOL_TABLE
voltab:		DS.B 4*128	;(vol * trk_trackvol) >> 8, vol 0-127, tracks 0-3 | OPTM
	ENDC

; ##### KONEY MOD ######
	IFNE INSTR_TRACKING
MED_TRK_0_INST:	DC.B 0		; sample# note...
MED_TRK_0_NOTE:	DC.B 0
MED_TRK_1_INST:	DC.B 0
MED_TRK_1_NOTE:	DC.B 0
MED_TRK_2_INST:	DC.B 0
MED_TRK_2_NOTE:	DC.B 0
MED_TRK_3_INST:	DC.B 0
MED_TRK_3_NOTE:	DC.B 0
MED_TRK_0_COUNT:	DC.W $4000
MED_TRK_1_COUNT:	DC.W $4000
MED_TRK_2_COUNT:	DC.W $4000
MED_TRK_3_COUNT:	DC.W $4000
	ENDC
	IFNE START_POS
MED_START_POS:	DC.W 0		; staRTS at...
	ENDC
	IFNE SONG_POS_TRACKING
MED_SONG_POS:	DC.W 0		; Well the position...
	ENDC
	IFNE BLOCK_LINE_TRACKING
MED_BLOCK_LINE:	DC.W 0		; Line of block
	ENDC
	IFNE STEP_SEQ
MED_STEPSEQ_POS:	DC.W -1		; Pos of the step sequencer 0-15 | FIX for start=1
	ENDC
	IFNE SHOW_RASTER_USAGE
RASTER_FRAME_LINES	EQU 313		; PAL lines per frame (NTSC: 263)
; All values are rasterlines in 8.8 fixed point ($0180 = 1.5 lines)
MED_RASTER_LAST:	DC.W 0		; last frame
MED_RASTER_AVG:	DC.W 0		; moving average (~16 frames)
MED_RASTER_PEAK:	DC.W 0		; highest seen, clear it to reset
MED_RASTER_T0:	DC.L 0		; VPOSR:VHPOSR at entry (internal)
	IFNE CIAB
MED_RASTER_SUM:	DC.W 0		; current frame so far (internal)
MED_RASTER_TOD:	DC.W 0		; frame counter of SUM (internal)
	ENDC
	ENDC
; ##### KONEY MOD ######
; Fields in struct InstrExt (easier to access this way rather than
; searching through the module).
holdvals:		DS.B 63
decays:		DS.B 63
finetunes:	DS.B 63
flags:		DS.B 63
ext_midipsets:	DS.W 63
outputdevs:	DS.B 63
		EVEN
	IFNE OPTM_RDTRK_FAST
; per instrument: hold, decay, 0, finetune, output dev, 0, 0, 0 (copy of
; the tables above, built by _InitModule) | OPTM
irec:		DS.B 63*8
	ENDC

; Below are the period tables. There's one table for each finetune position.
	IFNE SYNTH|IFFMOCT
	DC.W 3424,3232,3048,2880,2712,2560,2416,2280,2152,2032,1920,1812
	DC.W 1712,1616,1524,1440,1356,1280,1208,1140,1076,1016,960,906
	ENDC
per0:	DC.W 856,808,762,720,678,640,604,570,538,508,480,453
	DC.W 428,404,381,360,339,320,302,285,269,254,240,226
	DC.W 214,202,190,180,170,160,151,143,135,127,120,113
	DC.W 214,202,190,180,170,160,151,143,135,127,120,113
	DC.W 214,202,190,180,170,160,151,143,135,127,120,113
	DC.W 214,202,190,180,170,160,151,143,135,127,120,113
	IFNE SYNTH|IFFMOCT
	DC.W 3400,3209,3029,2859,2699,2547,2404,2269,2142,2022,1908,1801
	DC.W 1700,1605,1515,1430,1349,1274,1202,1135,1071,1011,954,901
	ENDC
per1:	DC.W 850,802,757,715,674,637,601,567,535,505,477,450
	DC.W 425,401,379,357,337,318,300,284,268,253,239,225
	DC.W 213,201,189,179,169,159,150,142,134,126,119,113
	DC.W 213,201,189,179,169,159,150,142,134,126,119,113
	DC.W 213,201,189,179,169,159,150,142,134,126,119,113
	DC.W 213,201,189,179,169,159,150,142,134,126,119,113
	IFNE SYNTH|IFFMOCT
	DC.W 3376,3187,3008,2839,2680,2529,2387,2253,2127,2007,1895,1788
	DC.W 1688,1593,1504,1419,1340,1265,1194,1127,1063,1004,947,894
	ENDC
per2:	DC.W 844,796,752,709,670,632,597,563,532,502,474,447
	DC.W 422,398,376,355,335,316,298,282,266,251,237,224
	DC.W 211,199,188,177,167,158,149,141,133,125,118,112
	DC.W 211,199,188,177,167,158,149,141,133,125,118,112
	DC.W 211,199,188,177,167,158,149,141,133,125,118,112
	DC.W 211,199,188,177,167,158,149,141,133,125,118,112
	IFNE SYNTH|IFFMOCT
	DC.W 3352,3164,2986,2819,2660,2511,2370,2237,2112,1993,1881,1776
	DC.W 1676,1582,1493,1409,1330,1256,1185,1119,1056,997,941,888
	ENDC
per3:	DC.W 838,791,746,704,665,628,592,559,528,498,470,444
	DC.W 419,395,373,352,332,314,296,280,264,249,235,222
	DC.W 209,198,187,176,166,157,148,140,132,125,118,111
	DC.W 209,198,187,176,166,157,148,140,132,125,118,111
	DC.W 209,198,187,176,166,157,148,140,132,125,118,111
	DC.W 209,198,187,176,166,157,148,140,132,125,118,111
	IFNE SYNTH|IFFMOCT
	DC.W 3328,3141,2965,2799,2641,2493,2353,2221,2097,1979,1868,1763
	DC.W 1664,1571,1482,1399,1321,1247,1177,1111,1048,989,934,881
	ENDC
per4:	DC.W 832,785,741,699,660,623,588,555,524,495,467,441
	DC.W 416,392,370,350,330,312,294,278,262,247,233,220
	DC.W 208,196,185,175,165,156,147,139,131,124,117,110
	DC.W 208,196,185,175,165,156,147,139,131,124,117,110
	DC.W 208,196,185,175,165,156,147,139,131,124,117,110
	DC.W 208,196,185,175,165,156,147,139,131,124,117,110
	IFNE SYNTH|IFFMOCT
	DC.W 3304,3119,2944,2778,2622,2475,2336,2205,2081,1965,1854,1750
	DC.W 1652,1559,1472,1389,1311,1238,1168,1103,1041,982,927,875
	ENDC
per5:	DC.W 826,779,736,694,655,619,584,551,520,491,463,437
	DC.W 413,390,368,347,328,309,292,276,260,245,232,219
	DC.W 206,195,184,174,164,155,146,138,130,123,116,109
	DC.W 206,195,184,174,164,155,146,138,130,123,116,109
	DC.W 206,195,184,174,164,155,146,138,130,123,116,109
	DC.W 206,195,184,174,164,155,146,138,130,123,116,109
	IFNE SYNTH|IFFMOCT
	DC.W 3280,3096,2922,2758,2603,2457,2319,2189,2066,1950,1841,1738
	DC.W 1640,1548,1461,1379,1302,1229,1160,1095,1033,975,920,869
	ENDC
per6:	DC.W 820,774,730,689,651,614,580,547,516,487,460,434
	DC.W 410,387,365,345,325,307,290,274,258,244,230,217
	DC.W 205,193,183,172,163,154,145,137,129,122,115,109
	DC.W 205,193,183,172,163,154,145,137,129,122,115,109
	DC.W 205,193,183,172,163,154,145,137,129,122,115,109
	DC.W 205,193,183,172,163,154,145,137,129,122,115,109
	IFNE SYNTH|IFFMOCT
	DC.W 3256,3073,2901,2738,2584,2439,2302,2173,2051,1936,1827,1725
	DC.W 1628,1537,1450,1369,1292,1220,1151,1087,1026,968,914,862
	ENDC
per7:	DC.W 814,768,725,684,646,610,575,543,513,484,457,431
	DC.W 407,384,363,342,323,305,288,272,256,242,228,216
	DC.W 204,192,181,171,161,152,144,136,128,121,114,108
	DC.W 204,192,181,171,161,152,144,136,128,121,114,108
	DC.W 204,192,181,171,161,152,144,136,128,121,114,108
	DC.W 204,192,181,171,161,152,144,136,128,121,114,108
	IFNE SYNTH|IFFMOCT
	DC.W 3628,3424,3232,3051,2880,2718,2565,2421,2285,2157,2036,1922
	DC.W 1814,1712,1616,1525,1440,1359,1283,1211,1143,1079,1018,961
	ENDC
per_8:	DC.W 907,856,808,762,720,678,640,604,570,538,508,480
	DC.W 453,428,404,381,360,339,320,302,285,269,254,240
	DC.W 226,214,202,190,180,170,160,151,143,135,127,120
	DC.W 226,214,202,190,180,170,160,151,143,135,127,120
	DC.W 226,214,202,190,180,170,160,151,143,135,127,120
	DC.W 226,214,202,190,180,170,160,151,143,135,127,120
	IFNE SYNTH|IFFMOCT
	DC.W 3588,3387,3197,3017,2848,2688,2537,2395,2260,2133,2014,1901
	DC.W 1794,1693,1598,1509,1424,1344,1269,1197,1130,1067,1007,950
	ENDC
per_7:	DC.W 900,850,802,757,715,675,636,601,567,535,505,477
	DC.W 450,425,401,379,357,337,318,300,284,268,253,238
	DC.W 225,212,200,189,179,169,159,150,142,134,126,119
	DC.W 225,212,200,189,179,169,159,150,142,134,126,119
	DC.W 225,212,200,189,179,169,159,150,142,134,126,119
	DC.W 225,212,200,189,179,169,159,150,142,134,126,119
	IFNE SYNTH|IFFMOCT
	DC.W 3576,3375,3186,3007,2838,2679,2529,2387,2253,2126,2007,1894
	DC.W 1788,1688,1593,1504,1419,1339,1264,1193,1126,1063,1003,947
	ENDC
per_6:	DC.W 894,844,796,752,709,670,632,597,563,532,502,474
	DC.W 447,422,398,376,355,335,316,298,282,266,251,237
	DC.W 223,211,199,188,177,167,158,149,141,133,125,118
	DC.W 223,211,199,188,177,167,158,149,141,133,125,118
	DC.W 223,211,199,188,177,167,158,149,141,133,125,118
	DC.W 223,211,199,188,177,167,158,149,141,133,125,118
	IFNE SYNTH|IFFMOCT
	DC.W 3548,3349,3161,2984,2816,2658,2509,2368,2235,2110,1991,1879
	DC.W 1774,1674,1580,1492,1408,1329,1254,1184,1118,1055,996,940
	ENDC
per_5:	DC.W 887,838,791,746,704,665,628,592,559,528,498,470
	DC.W 444,419,395,373,352,332,314,296,280,264,249,235
	DC.W 222,209,198,187,176,166,157,148,140,132,125,118
	DC.W 222,209,198,187,176,166,157,148,140,132,125,118
	DC.W 222,209,198,187,176,166,157,148,140,132,125,118
	DC.W 222,209,198,187,176,166,157,148,140,132,125,118
	IFNE SYNTH|IFFMOCT
	DC.W 3524,3326,3140,2963,2797,2640,2492,2352,2220,2095,1978,1867
	DC.W 1762,1663,1570,1482,1399,1320,1246,1176,1110,1048,989,933
	ENDC
per_4:	DC.W 881,832,785,741,699,660,623,588,555,524,494,467
	DC.W 441,416,392,370,350,330,312,294,278,262,247,233
	DC.W 220,208,196,185,175,165,156,147,139,131,123,117
	DC.W 220,208,196,185,175,165,156,147,139,131,123,117
	DC.W 220,208,196,185,175,165,156,147,139,131,123,117
	DC.W 220,208,196,185,175,165,156,147,139,131,123,117
	IFNE SYNTH|IFFMOCT
	DC.W 3500,3304,3118,2943,2778,2622,2475,2336,2205,2081,1964,1854
	DC.W 1750,1652,1559,1472,1389,1311,1237,1168,1102,1041,982,927
	ENDC
per_3:	DC.W 875,826,779,736,694,655,619,584,551,520,491,463
	DC.W 437,413,390,368,347,328,309,292,276,260,245,232
	DC.W 219,206,195,184,174,164,155,146,138,130,123,116
	DC.W 219,206,195,184,174,164,155,146,138,130,123,116
	DC.W 219,206,195,184,174,164,155,146,138,130,123,116
	DC.W 219,206,195,184,174,164,155,146,138,130,123,116
	IFNE SYNTH|IFFMOCT
	DC.W 3472,3277,3093,2920,2756,2601,2455,2317,2187,2064,1949,1839
	DC.W 1736,1639,1547,1460,1378,1301,1228,1159,1094,1032,974,920
	ENDC
per_2:	DC.W 868,820,774,730,689,651,614,580,547,516,487,460
	DC.W 434,410,387,365,345,325,307,290,274,258,244,230
	DC.W 217,205,193,183,172,163,154,145,137,129,122,115
	DC.W 217,205,193,183,172,163,154,145,137,129,122,115
	DC.W 217,205,193,183,172,163,154,145,137,129,122,115
	DC.W 217,205,193,183,172,163,154,145,137,129,122,115
	IFNE SYNTH|IFFMOCT
	DC.W 3448,3254,3072,2899,2737,2583,2438,2301,2172,2050,1935,1827
	DC.W 1724,1627,1536,1450,1368,1292,1219,1151,1086,1025,968,913
	ENDC
per_1:	DC.W 862,814,768,725,684,646,610,575,543,513,484,457
	DC.W 431,407,384,363,342,323,305,288,272,256,242,228
	DC.W 216,203,192,181,171,161,152,144,136,128,121,114
	DC.W 216,203,192,181,171,161,152,144,136,128,121,114
	DC.W 216,203,192,181,171,161,152,144,136,128,121,114
	DC.W 216,203,192,181,171,161,152,144,136,128,121,114

_periodtable:
	DC.L per_8,per_7,per_6,per_5,per_4,per_3,per_2,per_1,per0
	DC.L per1,per2,per3,per4,per5,per6,per7
	IFND __G2
		;section "ChipData",data_c	;,chip ;for A68k
	ENDC
	IFD __G2
		;section "ChipData",data_c	;this is for Devpac 2
	ENDC
		XDEF	_modnum
	IFNE EASY
	;easymod:	INCBIN	"med/octamed_test.med"	;<<<<< MODULE NAME HERE!
	ENDC
	;IFEQ SPLIT_RELOCS
;_chipzero: DC.L 0	; MOVE this to chip ram after SAMPLES!
	;ENDC
_modnum:	DC.W 0	; number of module to play

; macros for entering offsets
DEFWORD	MACRO
\1	EQU OFFS
OFFS	SET OFFS+2
	ENDM
DEFBYTE	MACRO
\1	EQU OFFS
OFFS	SET OFFS+1
	ENDM
DEFLONG	MACRO
\1	EQU OFFS
OFFS	SET OFFS+4
	ENDM

OFFS	SET 0
	; the track-data structure definition:
	DEFBYTE	trk_prevnote	;previou	s note number (0 = none, 1 = C-1..)
	DEFBYTE	trk_previnstr	;previous instrument number
	DEFBYTE	trk_prevvol	;previous volume
	DEFBYTE	trk_prevmidich	;previous MIDI channel
	DEFBYTE	trk_prevmidin	;previous MIDI note
	DEFBYTE	trk_noteoffcnt	;note-off counter (hold)
	DEFBYTE	trk_inithold	;default hold for this instrument
	DEFBYTE	trk_initdecay	;default decay for....
	DEFBYTE	trk_stransp	;instrument tranSPose
	DEFBYTE	trk_finetune	;finetune
	DEFWORD	trk_soffset	;new sample offset | don't sep this AND 2 below!
	DEFBYTE	trk_miscflags	;bit: 7 = cmd 3 exists, 0 = cmd E exists
	DEFBYTE	trk_currnote	;note on CURRENT line (0 = none, 1 = C-1...)
	DEFBYTE	trk_outputdev	;output device
	DEFBYTE	trk_fxtype	;fx type: 0 = norm, 1 = none, -1 = MIDI
	DEFLONG	trk_previnstra	;ADDress of the previous instrument data
	DEFWORD	trk_trackvol
	; the following data only on tracks 0 - 3
	DEFWORD	trk_prevper	;previous period
	DEFLONG	trk_audioaddr	;hardware audio channel base ADDress
	DEFLONG	trk_sampleptr	;pointer to sample
	DEFWORD	trk_samplelen	;length (>> 1)
	DEFWORD	trk_porttrgper	;portamento (cmd 3) target period
	DEFBYTE	trk_vibshift	;viBRAto shift for ASR instruction
	DEFBYTE	trk_vibrspd	;viBRAto SPeed/size (cmd 4 qualifier)
	DEFWORD	trk_vibrsz	;viBRAto size
	DEFLONG	trk_synthptr	;pointer to synthetic/hybrid instrument
	DEFWORD	trk_arpgoffs	;SYNTH: current arpeggio offset
	DEFWORD	trk_arpsoffs	;SYNTH: arpeggio restart offset
	DEFBYTE	trk_volxcnt	;SYNTH: volume execute counter
	DEFBYTE	trk_wfxcnt	;SYNTH: waveform execute counter
	DEFWORD	trk_volcmd	;SYNTH: volume commAND pointer
	DEFWORD	trk_wfcmd		;SYNTH: waveform commAND pointer
	DEFBYTE	trk_volwait	;SYNTH: counter for WAI (volume list)
	DEFBYTE	trk_wfwait	;SYNTH: counter for WAI (waveform list)
	DEFWORD	trk_synthvibspd	;SYNTH: viBRAto SPeed
	DEFWORD	trk_wfchgspd	;SYNTH: period change
	DEFWORD	trk_perchg	;SYNTH: curr. period change from trk_prevper
	DEFLONG	trk_envptr	;SYNTH: envelope waveform pointer
	DEFWORD	trk_synvibdep	;SYNTH: viBRAto depth
	DEFLONG	trk_synvibwf	;SYNTH: viBRAto waveform
	DEFWORD	trk_synviboffs	;SYNTH: viBRAto pointer
	DEFBYTE	trk_initvolxspd	;SYNTH: volume execute SPeed
	DEFBYTE	trk_initwfxspd	;SYNTH: waveform execute SPeed
	DEFBYTE	trk_volchgspd	;SYNTH: volume change
	DEFBYTE	trk_prevnote2	;SYNTH: previous note
	DEFBYTE	trk_synvol	;SYNTH: current volume
	DEFBYTE	trk_synthtype	;>0 = synth, -1 = hybrid, 0 = no synth
	DEFLONG	trk_periodtbl	;pointer to period table
	DEFWORD	trk_prevportspd	;portamento (cmd 3) SPeed
	DEFBYTE	trk_decay		;decay
	DEFBYTE	trk_fadespd	;decay SPeed
	DEFLONG	trk_envrestart	;SYNTH: envelope waveform restart point
	DEFBYTE	trk_envcount	;SYNTH: envelope counter
	DEFBYTE	trk_split		;0 = this channel not SPlitted (OctaMED V2)
	DEFWORD	trk_newper	;new period (for synth use)
	DEFBYTE	trk_vibroffs	;viBRAto table offset \ DON'T SEPARATE
	DEFBYTE	trk_tremoffs	;tremolo table offset /
	DEFWORD	trk_tremsz	;tremolo size
	DEFBYTE	trk_tremspd	;tremolo SPeed
	DEFBYTE	trk_tempvol	;temporary volume (for tremolo)
	DEFWORD	trk_vibrAdjust	;viBRAto +/- change from base period \ DON'T SEPARATE
	DEFWORD	trk_arpadjust	;arpeggio +/- change from base period/
	;END
	IFNE OPT_ROWF
	IFNE (trk_soffset&1)|(trk_inithold&1)|(trk_previnstra&1)
	FAIL	"OPTM_ROW_FAST writes trk_soffset, trk_inithold and trk_previnstra as longs"
	ENDC
	ENDC
	IFNE OPTM_NOTE_TABLE
	IFNE (trk_outputdev&1)|(trk_soffset&1)
	FAIL	"OPTM_NOTE_TABLE reads trk_outputdev/trk_fxtype and trk_soffset as words"
	ENDC
	ENDC
