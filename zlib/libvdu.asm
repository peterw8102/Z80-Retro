;==================================================================================
; libvdu
; Output driver that uses the memory mapped VDU card to emulate a basic
; VT100/ANSI terminal. No intention of implementing the entire VT100
; escape sequences, just the popular subset that's most frequently used.
;
; When required the video memory is mapped into the CPU bank 1 memory slot.
;
; This code includes logic to install a bespoke character set or to
; (re-)install the default character set.
;==================================================================================
; import config.asm
import defs.asm

  public V_INIT,V_PRT,V_CTOG


; Definitions
PG_REG      EQU   $66        ; Bank 2
VPAGE       EQU   $FF        ; Last page

LNCHRS      EQU   80         ; Number of characters in a row
NUMLNS      EQU   30         ; Number of lines

; Start of video memory (when page FF mapped to top)
CHRSET      EQU   $0000      ; 4K from here
VIDEOM      EQU   $2000      ; Actual video memory to BLT to

; Location of CHR$ 255 used for the cursor
CURCHR      EQU   CHRSET+255*16

; Number of characters on the screen 80x30 characters)
PGCHRS      EQU   LNCHRS * NUMLNS

; Address of last byte of video memory
LASTBYTE    EQU   VIDEOM + PGCHRS - 1

; Address of start of last line in video memory.
LASTLN      EQU   VIDEOM + PGCHRS - LNCHRS


; Macros for mapping/unmapping video memory
MAPMEM   MACRO
         LD      A,VPAGE
         OUT     (PG_PORT0),A
         ENDM

CLRMEM   MACRO
         LD      A,(APPPAGE)
         OUT     (PG_PORT0),A
         ENDM


; ------ V_PRT
; This is the only application entry point to the display driver (the others are
; for initialisation and cursor blinking). Process the character in the accumulator.
; How the character processed is dependent on the current state of the parsing
; engine, which in turn depends on previous characters.
; INPUT:  A  - Character to process
;
; All registers EXCEPT the accumulator are preserved.
V_PRT:      PUSH    HL
            PUSH    DE
            PUSH    BC

						; Save state
            LD      HL,VPTR
            LD      DE,VOLD
            CALL    CP4

            LD      C,A
            XOR     A
            LD      (VMASK),A
            MAPMEM
            LD      A,C

						; Process the character in A in the context of the current
						; VSTATEV state machine value.
            LD      HL,(VSTATEV)
            CALL    CALLHL

            CLRMEM
            LD      (VMASK),A
            POP     BC
            POP     DE
            POP     HL
            RET


; ------ NORMAL
; Default state handler for the NORMAL case. Check whether the character to be
; processed is the start of a known sequence and if not write it to the VDU.
; If it's the start of a sequence then change the state machine appropriately.
NORMAL:     CALL    CURS_OFF
						CP      CR
						JR      Z,V_CR
            CP      LF
            JR      Z,V_DOWN
            CP      TAB
            JR      Z,V_TAB
            CP      FF
            JR      Z,V_CLS
            CP      DEL
            JR      Z,V_DEL
            CP      BS
            JR      Z,V_BS
            CP      ESC
            JR      Z,V_ESC
            CP      CSI          ; The 8 bit equivalent to ESC [
            JR      Z,V_CSI
            CALL    Q_INS        ; Check if we're in insert mode
            LD      HL,CATTR
            OR      (HL)
            LD      HL,(VPTR)    ; Normal character
            LD      (HL),A
            JR      V_RIGHT      ; Move on

; ------ V_INIT
; Initialise the VDU:
;   1. Copy the default character set into the video card
;   2. Clear the display memory to all spaces
;   3. Initialse VPTR and VCOL.VLINE to top-left
;   4. Initialise the cursor (to the space char)
;
; INPUTS: A  - contains the page to be restored at the end of a VDU operation.
;         HL - points to the character set definition that MUST BE IN mapped
;              memory and NOT in BANK 0.
;         B  - 0: Copy Flash character set as-is
;              1: Create inverse video of characters for upper 128 byte range
;
V_INIT:   LD     (APPPAGE),A
          XOR    A
					LD     (VCURS),A
					LD     (VMASK),A
          MAPMEM

					LD       A,B        ; Save mode flag
					LD       DE,CHRSET
					LD       BC,0800h   ; Always copy the first 2K (128 characters)
					LDIR
          OR       A          ; Test mode flag (originally from B)
          JR       NZ,.invert ; No, so go create an inverse video set
					LD       B,08h      ; Copy the rest of the character set
          LDIR
          JR       .end

.invert:  LD       B,08h      ; 2K
          LD       HL,CHRSET  ; Source address
.next:    LD       A,(HL)
          CPL
          LD       (DE),A
          INC      HL
          INC      DE
          DEC      BC
          LD       A,B
          OR       C
          JR       NZ,.next

.end:     CALL     V_CLS
					CALL     CURS_ON
          CLRMEM
					LD       A,1
					LD       (VMASK),A   ; Re-enable cursor ISR
          RET


; ------ V_SCRUP
; Scroll up - will scroll the current scroll region and clear the bottom line.
V_SCRUP:    LD      DE,(SCR_MTOP)
            LD      HL,LNCHRS
            ADD     HL,DE          ; HL: Start of second line, DE top region line
            LD      BC,(SCR_MSZ)   ; Number of characters to LDIR (Should be 80 less than region size)
            LDIR                   ; Leaves DE pointing directly at the bottom line
            JR      CLRLN          ; Clear bottom line and return

; ------ V_SCRDN
; Scroll down - will scroll characters down one line and clear the top line.
V_SCRDN:    LD      HL,(SCR_MBOT)
						LD      D,H
						LD      E,L
						LD      BC,-LNCHRS
						ADD     HL,BC             ; HL is the start of the last line in the croll region
						LD      BC,(SCR_MSZ)
						LDDR
            LD DE,  (SCR_MTOP)

						; Fall through directly into CLRLN
						; JR      CLRLN          ; Clear top line (DE is already SCR_MTOP after LDDR)

; Clear a single 80-character line to spaces.
; Input:  DE = start of line
; Destroys: BC, DE, HL
CLRLN:      EX      DE,HL
            LD      BC,LNCHRS
            ; Drop through to FILLSP

; ------ FILLSP
; Fill BC characters starting at HL with spaces (' '). Safely
; handles BC = 0 or 1.
; Input:  HL = start address, BC = count
; Destroys: A, BC, DE, HL
FILLSP:     LD      A,B
            OR      C
            RET     Z              ; Nothing to fill (BC == 0)
            LD      (HL),' '
            DEC     BC
            LD      A,B
            OR      C
            RET     Z              ; Only 1 character needed filling
            LD      D,H
            LD      E,L
            INC     DE
            LDIR
            RET


; ------ CHINSDEL
; Shared setup for V_CHINS and V_CHDEL.
; Out: Carry SET if VARG1 >= remaining chars on line (caller should erase to EOL).
;      Carry CLEAR if shift needed:
;        A = count of chars to shift (1..79), B = 0, C = VARG1 (1..79)
CHINSDEL:   LD      A,(VARG1)       ; How many characters to insert
            OR      A
            JR      NZ,.vok         ; If it's zero then make it 1. Answer must be at least 1!
            INC     A               ; 0 defaults to 1
            LD      (VARG1),A
.vok:       LD      C,A             ; C = VARG1 (1..255)
            LD      A,LNCHRS        ; 80
            LD      HL,VCOL         ; Points to current position, eg 12
            SUB     (HL)            ; A = remaining chars from VCOL to end of line (1..80). eg 80-12 = 68
            SUB     C               ; A = chars to shift = (80 - VCOL) - VARG1. eg 80-12-1 = 67
            RET     C               ; Carry set -> VARG1 > remaining chars -> erase to EOL!
						LD      B,0
            RET     NZ              ; Carry clear, A > 0 -> need to shift A chars!
            SCF                     ; A == 0 (VARG1 == remaining chars) -> treat as erase to EOL!
            RET

; ------ V_CHINS (ESC [ Pn @ - Insert Character)
; ------ Insert `n` blank characters at the current cursor position. Cursor doesn't move.
V_CHINS:    CALL    CHINSDEL
            JR      C,_ertoend      ; VARG1 >= remaining chars -> clear to EOL

            PUSH    BC              ; Save BC = VARG1 (B=0, C=VARG1)
            PUSH    AF              ; Save A = chars to shift

            ; Compute end of line - 1: VPTR + (79 - VCOL)
            LD      A,LNCHRS-1      ; Eg 79
            LD      HL,VCOL         ; Current cursor position, eg 12
            SUB     (HL)            ; 79-12 = 67
            LD      E,A
            LD      D,0
            LD      HL,(VPTR)       ; Current position plus number of characters to insert
            ADD     HL,DE           ; HL = last char of current line
            LD      D,H
            LD      E,L             ; DE = dest (end of line - 1)
            OR      A
            SBC     HL,BC           ; HL = src (dest - VARG1)

            POP     AF              ; A = chars to shift
            LD      C,A             ; BC = chars to shift (B is still 0!)
            LDDR                    ; Shift right! (Leaves DE = VPTR + VARG1 - 1)

            LD      HL,(VPTR)
            POP     BC              ; BC = VARG1 spaces to fill
            JR      _ch_fill


; ------ V_CHDEL (ESC [ Pn P - Delete Character)
; ------ Delete `n` blank characters at the current cursor position. Cursor doesn't move.
V_CHDEL:    CALL    CHINSDEL
            JR      C,_ertoend      ; VARG1 >= remaining chars -> clear to EOL

            LD      C,A             ; BC = chars to shift (B is already 0!)
            LD      DE,(VPTR)       ; DE = dest (VPTR)
            LD      A,(VARG1)
            LD      L,A
            LD      H,0
            PUSH    HL              ; Save VARG1 spaces to fill at end of line
            ADD     HL,DE           ; HL = src (VPTR + VARG1)
            LDIR                    ; Shift left! (Leaves DE = start of trailing space area!)

            EX      DE,HL           ; HL = start of trailing spaces
            POP     BC              ; BC = VARG1 spaces to fill

_ch_fill:   CALL    FILLSP
_ch_done:   CALL    V_NORM          ; Reset VSTATEV=NORMAL, VARG1=0, VARG2=0, and run CURS_MK
            JR      CURS_ON         ; Restore cursor and return



; ------ _ertoend
; Erase from cursor to end of line and restore state + cursor.
_ertoend:   XOR     A
            LD      (VARG1),A
            CALL    L_LNERASE       ; Erases to EOL and calls V_NORM
            JR      CURS_ON         ; Restore cursor (fixes invisible cursor bug!)



; ------ V_LNINS - Insert a line at the current cursor position but ONLY if
; the cursor is within the scroll region. If this is the bottom line of the
; scroll region then the line is cleared.
V_LNINS:    CALL    LNINSDEL        ; Sets up VPTR=start of line, clamps VARG1, handles full clear
            JR      Z,_insdel_e     ; Nothing left to scroll -> reset state & cursor

            ; Going to have to scroll the number of lines we're inserting.
            ; Work out/ do the block copy. A and VARG1 contain number of rows that need to
            ; be scrolled.
						; Compute source end = SCR_MBOT - (VARG1 * 80)
						LD      DE,0
						LD      A,(VARG1)
            CALL    Aby80           ; HL = VARG1 * 80
						EX      DE,HL           ; DE = VARG1 * 80
						LD      HL,(SCR_MBOT)
						OR      A               ; Clear carry
            SBC     HL,DE           ; HL = source end (1 past last byte to move)

						; Byte count to move = HL - VPTR
            PUSH    HL
            LD      DE,(VPTR)
            OR      A
            SBC     HL,DE
            LD      B,H
            LD      C,L             ; BC = byte count to copy
            POP     HL
            DEC     HL              ; HL = last source byte
            LD      DE,(SCR_MBOT)
            DEC     DE              ; DE = last destination byte
            LDDR                    ; Shift lines down!

            ; Clear VARG1 lines starting at VPTR (DE+1 is exact end of cleared area!)
            LD      HL,(VPTR)
            EX      DE,HL           ; DE = VPTR, HL = last cleared byte
            INC     HL              ; HL = 1 past last cleared byte
            OR      A
            SBC     HL,DE           ; HL = VARG1 * 80 bytes to clear
            LD      B,H
            LD      C,L
            EX      DE,HL           ; HL = VPTR, BC = count
            CALL    FILLSP
            JR      _insdel_e



; ------ V_LNDEL - Delete VARG1 lines at the current cursor position but ONLY if
; the cursor is within the scroll region. If this is the bottom line of the
; scroll region then the line is cleared.
V_LNDEL:    CALL    LNINSDEL        ; Check parameters and llok for shortcuts
            JR      Z,_insdel_e     ; Nothing left to scroll -> reset state & cursor

            ; Source start = VPTR + (VARG1 * 80)
            LD      DE,(VPTR)
            LD      A,(VARG1)
            CALL    Aby80           ; HL = VPTR + (VARG1 * 80)

            ; Byte count to move = SCR_MBOT - HL
            PUSH    HL
						EX      DE,HL
            LD      HL,(SCR_MBOT)    ; HL = SCR_MBOT, DE = source start
            OR      A
            SBC     HL,DE
            LD      B,H
            LD      C,L             ; BC = byte count to copy
            POP     HL              ; HL = source start
            LD      DE,(VPTR)       ; DE = destination start
            LDIR                    ; Shift lines up! (Leaves DE = start of bottom area to clear!)

            ; Clear from DE to SCR_MBOT
            LD      HL,(SCR_MBOT)
            OR      A
            SBC     HL,DE           ; HL = bytes to clear
            LD      B,H
            LD      C,L
            EX      DE,HL           ; HL = start of area to clear, BC = count
            CALL    FILLSP

_insdel_e:  CALL    V_NORM          ; Reset VSTATEV=NORMAL, VARG1=0, VARG2=0, and run CURS_MK
            JP      CURS_ON         ; Restore cursor and return

; Shared setup for V_LNINS and V_LNDEL.
; Out: Z set if operation complete (nothing to scroll), Z clear if caller must scroll.
LNINSDEL:   CALL    isCInReg        ; C clear if inside region, L = VLINE
            JR      C,.noop         ; Outside scroll region -> do nothing (VT100 spec)

            ; Clamp VARG1 to 1..127
            LD      A,(VARG1)
            AND     $7F
            JR      NZ,.vok
            INC     A
.vok:       LD      (VARG1),A

            ; Move cursor to column 0 of current line (VT100 IL/DL homes column)
            CALL    V_CR

            ; Total lines remaining in scroll region from VLINE to SCR_BOT inclusive
            LD      HL,VLINE
            LD      A,(SCR_BOT)
            SUB     (HL)
            INC     A               ; Remaining lines = (SCR_BOT - VLINE) + 1 (fixes off-by-one!)
            LD      L,A             ; L = remaining lines
            LD      A,(VARG1)
            CP      L               ; Is VARG1 < remaining lines?
            JR      C,.doscroll     ; Yes -> caller must scroll (returns with Z clear!)

            ; VARG1 >= remaining lines -> just clear from VPTR to SCR_MBOT!
            ; (Also automatically handles cursor on SCR_BOT, saving the separate .notlast check!)
            LD      HL,(SCR_MBOT)
            LD      DE,(VPTR)
            OR      A
            SBC     HL,DE
            LD      B,H
            LD      C,L             ; BC = bytes from VPTR to SCR_MBOT
            EX      DE,HL           ; HL = VPTR
            CALL    FILLSP

.noop:      XOR     A               ; Return Z set (nothing left for caller to do)
            RET

.doscroll:  OR      A               ; A >= 1, so OR A guarantees Z clear!
            RET

; Return carry CLEAR if the current (VLINE) is within the scroll region.
; C:     Set if inside scroll region
; L:     Contains VLINE
isCInReg:   LD      A,(VLINE)
isInReg:  	LD      HL,SCR_TOP
						CP      (HL)   ; Is A < SCR_TOP?
						RET     C      ; Yes -> outside (Carry already set)
						INC     HL     ; HL -> SCR_BOT
            CP      (HL)   ; Compare A against SCR_BOT
						RET     Z      ; A == SCR_BOT -> inside (Carry is clear!)
						CCF            ; A < SCR_BOT (C=1 -> C=0 inside), A > SCR_BOT (C=0 -> C=1 outside)
            RET


; ------ V_NORM
; Clear state machine back to 'NORMAL' - generally the end of an escape sequence.
V_NORM:    LD      HL,0
					 LD      (VARG1),HL      ; Clears both VARG1 and VARG2 to zero
					 ; Fall through into V_RSTST!

; ------ V_RSTST
; Reset state vector to NORMAL and update cursor hardware/bitmap.
V_RSTST:    LD      HL,NORMAL
            LD      (VSTATEV),HL
            JR      CURS_MK


; ------ V_ESC
; Start of an escape sequence. Change state.
V_ESC:     LD       HL,P_ESC
           LD       (VSTATEV),HL
           RET

; Escape character pressed. Decide what to do. Some are a continuation of other
; sequences.
P_ESC:     CP      '['
           JR      Z,V_CSI
           CP      ESC
           JR      Z,V_NORM
           CP      '7'
           JR      Z,L_SAVEC

           ; The following change cursor position so switch off.
           CALL    CURS_OFF
           CP      '8'
           JR      Z,L_RESTC
           CP      'M'
           JR      Z,L_SUP         ; Similar to L_UP but will scroll if at top of scroll region.
           CP      'D'
           JR      Z,L_DOWN

           ; Unknown sequence
           JR      V_NORM

; ------ V_CSI
; 0x9B pressed or '[' after ESC
V_CSI:     LD      HL,0
           LD      (VARG1),HL      ; Clear VARG1 an VARG2
					 LD      HL,VARG1
           LD      (ARGPTR),HL
					 LD      HL,P_CSI
           LD      (VSTATEV),HL
           RET


; ------ _DIGIT
; Check whether the character in A is a digit and if it is then adjust
; the current input argument. If it's a ';' then move to the second argument.
; Return Z:  Processed, no further action
;       !Z:  Unprocessed character (A unchanged)
_DIGIT:    CP      ';'
           JR      Z,.semi      ; Check ';' first so A stays completely untouched!
           CP      '0'
					 RET     C            ; < '0' -> unprocessed (A unchanged, NZ guaranteed)
					 CP      '9'+1
           JR      NC,.notdec

					 ; Decimal digit. Add into argument
					 SUB     '0'
					 LD      D,A
           LD      HL,(ARGPTR)
           LD      A,(HL)       ; Current value
           ADD     A            ; x2
           LD      E,A          ; Store x2
           ADD     A            ; x4
           ADD     A            ; x8
           ADD     E            ; x8+x2 = x10
           ADD     D            ; Add in new digit
           LD      (HL),A
           XOR     A            ; Processed so return zero (with Z set)
           RET

.semi:     LD      HL,VARG2
					 LD      (ARGPTR),HL
           XOR     A            ; processed.
           RET
.notdec:   OR      A            ; Clear Z flag (A >= '9'+1 so A != 0 -> NZ guaranteed!)
					 RET


; ESC [ seen.
P_CSI:     CALL    _DIGIT
           RET     Z           ; Nothing more to do.

					 CP      '?'
           JR      Z,.csiq     ; Unknown - reset state.

           CALL    CURS_OFF

           CP      'r'
           JR      Z,L_REGION
           CP      'A'
           JR      Z,L_UP
           CP      'B'
           JR      Z,L_DOWN
           CP      'C'
           JR      Z,L_RIGHT
           CP      'D'
           JR      Z,L_LEFT
           CP      'H'
           JR      Z,L_MOVE
           CP      'J'
           JR      Z,L_ERASE
           CP      'K'
           JR      Z,L_LNERASE
           CP      'S'
           JR      Z,L_NSCUP
           CP      'T'
           JR      Z,L_NSCDN
           CP      'L'
           JR      Z,V_LNINS
           CP      'M'
           JR      Z,V_LNDEL
           CP      '@'
           JR      Z,V_CHINS
           CP      'P'
           JR      Z,V_CHDEL
           CP      'h'
           JR      Z,L_INS      ; Insert mode
           CP      'l'
           JR      Z,L_OVER     ; Overwrite mode
           CP      'm'
           JR      Z,L_ATTR     ; Overwrite mode

           ; Enter CSIQ state
.csiq:     LD      HL,P_CSIQ
           LD      (VSTATEV),HL
           RET


; ESC [ ? sequence seen
P_CSIQ:    CALL    _DIGIT
           RET     Z           ; Nothing more to do.

           CALL    CURS_OFF
           CP      'h'
           JR      Z,L_EN
           CP      'l'
           JR      Z,L_DIS
					 JR      _csiq_end

           ; All other options reset the state
           LD      HL,NORMAL
           LD      (VSTATEV),HL

           JR      V_NORM


; ------ V_TAB
; Move cursor forward until the next 8th char. Inefficient at
; the moment!
V_TAB:      LD      A,(VCOL)
            LD      C,A         ; Save original VCOL
						ADD     A,8         ; Move forward 8 characters
						AND     $F8         ; And prevernt moving beyond the next tab
						CP      LNCHRS      ; If one beyond the end of the line then VT100 should clamp at last char
						JR      C,.tabok
						LD      A,LNCHRS-1  ; Lock at last position on line to conform with VT100 spec

.tabok:     LD      (VCOL),A
            SUB     C           ; Subtract the original number
						LD      E,A
						LD      D,0
            LD      HL,(VPTR)
						ADD     HL,DE       ; New VPTR position
            LD      (VPTR),HL
            JR      V_ADJ       ; Adjust the position


; ------ V_BS
; Delete the character to the left of the current location and move the cursor left one space, unless at the start of the line.
V_BS:       LD      A,(VCOL)
            OR      A
            RET     Z
            LD      A,(VCEN)
            PUSH    AF
            XOR     A
            CALL    V_CENABLE      ; Disable the cursor
            CALL    V_LEFT
            POP     AF
            JR      V_CENABLE       ; Restore cursor state

; ------ V_DEL
; Delete the character at the current location and move leave the cursor unchanged
V_DEL:      LD      A,(VCOL)
            OR      A
            RET     Z
            JR      V_CHDEL


; ------ V_CR
; Move to the start of the current line.
V_CR:       LD      HL,VCOL
            LD      E,(HL)
            XOR     A
						LD      (HL),A
            LD      D,A
            LD      HL,(VPTR)
            SBC     HL,DE
            LD      (VPTR),HL
            JR      CURS_MK

; ---- V_CLS
; Fill the entire 80x30 line display with spaces
V_CLS:    LD      HL,VIDEOM
          LD      (VPTR),HL
					LD      BC,PGCHRS
					CALL    FILLSP         ; Clear the entire screen
          LD      HL,0
          LD      (VLINE),HL
          JR      CURS_MK

; ------ LOOP
; Call the routine in HL the number of times specified
; by VARG1. If VARG1 is zero then call the routine once.
LOOP:       LD      A,(VCEN)
            PUSH    AF
            XOR     A
            CALL    V_CENABLE      ; Disable the cursor
            LD      A,(VARG1)
            OR      A
            JR      NZ,.cntok
            INC     A              ; 0 defaults to 1 iteration
.cntok:     LD      B,A            ; Loop counter

.next:      PUSH    BC             ; Preserve loop counter B
            PUSH    HL             ; Preserve target routine address HL
            CALL    CALLHL         ; Execute one step
            POP     HL
						POP     BC
						DJNZ    .next

						CALL    V_NORM
            POP     AF
            JR      V_CENABLE       ; Restore cursor state

CALLHL:     JP      (HL)

; ------ Define the scroll region (top,bottom]
; First parameter is the top, second in the bottom.
L_REGION:   LD      A,(VARG2)
            OR      A
						JR      .hasbot
						LD      A,NUMLNS
						LD      (VARG2),A
.hasbot:    CALL    ARGNORM         ; L:VARG1, H:VARG2
            DEC     L               ; Convert top to 0-based
            LD      A,L
            CP      NUMLNS          ; Out of range (>= NUMLNS)?
            JR      C,.topok
            LD      L,NUMLNS-1
.topok:     DEC     H               ; Convert bottom to 0-based
            LD      A,H
            CP      NUMLNS          ; Out of range (>= NUMLNS)?
            JR      C,.botok
            LD      H,NUMLNS-1
.botok:     LD      A,L
            CP      H               ; Require top < bottom (at least 2 lines in region)
            JR      NC,V_NORM       ; Invalid region -> ignore and reset state

            LD      (SCR_TOP),HL    ; Store SCR_TOP (L) and SCR_BOT (H) in one 16-bit write!
            PUSH    HL              ; Save L=top, H=bottom

            ; SCR_MTOP = VIDEOM + (top * 80)
            LD      A,L
            LD      DE,VIDEOM
            CALL    Aby80
            LD      (SCR_MTOP),HL
            EX      DE,HL           ; DE = SCR_MTOP (saved for SCR_MSZ!)

            ; SCR_MSZ = (bottom * 80) - (top * 80) = (VIDEOM + bottom*80) - SCR_MTOP
            POP     AF              ; A = H (bottom line)
            PUSH    DE              ; Save SCR_MTOP
            LD      DE,VIDEOM
            CALL    Aby80           ; HL = start of bottom line (VIDEOM + bottom*80)
            LD      (SCR_LASTL),HL  ; (Optional: omit if you removed SCR_LASTL earlier!)
            POP     DE              ; DE = SCR_MTOP
            PUSH    HL              ; Save start of bottom line
            OR      A
            SBC     HL,DE           ; HL = (bottom - top) * 80 = SCR_MSZ!
            LD      (SCR_MSZ),HL

            ; SCR_MBOT = start of bottom line + 80 (1 past last byte of region, matching your V_SCRDN!)
            POP     HL              ; HL = start of bottom line
            LD      DE,LNCHRS       ; Note: see check below on +79 vs +80!
            ADD     HL,DE
            LD      (SCR_MBOT),HL
            JR      V_NORM


; ------ L_SAVEC (ESC 7) & L_RESTC (ESC 8)
; Save / restore 4-byte cursor block (VPTR, VLINE, VCOL).
L_RESTC:    LD      HL,VSAVED
            LD      DE,VPTR
            CALL    CP4
            CALL    V_NORM          ; Reset state machine and run CURS_MK
            JR      CURS_ON         ; Restore cursor on screen (fixes invisible cursor bug!)

L_SAVEC:    LD      HL,VPTR
            LD      DE,VSAVED
						CALL    CP4
            JR      V_NORM          ; Reset state machine and run CURS_MK

; CP4 - Copy 4 bytes from HL to DE
; HL, DE and BC are all changed.
CP4:        LDI
            LDI
						LDI
            LDI
						RET



; ------ ARGNORM
; Normalise ARG1 and ARG2. If the value of either is zero then make it one. Return
; ARG1 in L and ARG2 in H
ARGNORM:    LD      HL,(VARG1)            ; Arg1 and arg2 in HL
            LD      A,L
            OR      A
            JR      NZ,.ok1
            INC     L
.ok1:       LD      A,H
            OR      A
            JR      NZ,.ok2
            INC     H
.ok2:       LD      (VARG1),HL
            RET



; ------ Move cursor position to the [arg1, arg2] values. Both are 1 based
L_MOVE:     CALL    ARGNORM
            DEC     H
            DEC     L
            LD      (VLINE),HL            ; Store as new position
            CALL    CALCVPT               ; Re-calculate VPTR
            JR      V_ADJ                 ; Adjust for out of range


L_LEFT:     LD      HL,V_LEFT
            JR      LOOP

L_RIGHT:    LD      HL,V_RIGHT
            JR      LOOP

L_UP:       LD      HL,V_UP
            JR      LOOP

L_DOWN:     LD      HL,V_DOWN
            JR      LOOP

L_NSCUP:    LD      HL,V_SCRUP
            JR      LOOP

L_NSCDN:    LD      HL,V_SCRDN
            JR      LOOP

; ------ Enable or disable the cursor. The arg MUST be 25.
L_EN:      LD      B,80h          ; Non-zero for V_CENABLE, $80 for CATTR
           JR      _csiq_set

L_DIS:     LD      B,$00           ; 0 for V_CENABLE, $00 for CATTR
_csiq_set: LD      A,(VARG1)
           CP      25              ; Mode 25: DECTCEM (Show/Hide Cursor)
           JR      Z,.cursor
           CP      5               ; Mode 5: DECSCNM (Inverse Video)
           JR      NZ,_csiq_end    ; Unsupported private mode -> clean exit
           LD      A,B
           LD      (CATTR),A
           JR      _csiq_end

.cursor:    LD      A,B
            LD      (VCEN),A        ; Store enable flag (V_NORM + CURS_ON will draw/hide it!)
						JR      _csiq_end       ; Shows cursor if VCEN != 0, or leaves it off if VCEN == 0!

; ------ Switch between overwrite and insert mode.
L_INS:     LD      BC,0x0103    ; B = 1 (VINS = insert), C = $03 (underline mask)
           JR      _set_ins

L_OVER:    LD      BC,0x00FF    ; B = 0 (VINS = overwrite), C = $FF (block mask)
_set_ins:  LD      A,(VARG1)
           CP      4            ; Mode 4 = Insert/Replace Mode (IRM)
					 JR      NZ,_csiq_end
					 LD      A,B
           LD      (VINS),A
					 LD      A,C
					 LD      (VCMASK),A
           LD      HL,VCURS
           INC     (HL)
           JR      _csiq_end

; ------ L_ATTR
; Set character attributes. Currently only support inverse video.
L_ATTR:   LD      A,(VARG1)
          OR      A
          JR      Z,.invoff
          CP      7
          JR      NZ,_csiq_end           ; Not recognised
          LD      A,80h
.invoff:  LD      (CATTR),A

_csiq_end:CALL    V_NORM
          JR      CURS_ON

; ------ No loop count for this one. If at the top of the scroll area then
; scroll up. Otherwise move the cursor up one line.
L_SUP:      LD      HL,SCR_TOP
            LD      A,(VLINE)             ; Where we are now
						CP      (HL)                  ; Are we at SCR_TOP (top of region)?
						JR      NZ,V_UP               ; No -> move cursor up one line
						CALL    V_SCRDN               ; Yes -> scroll region down and stay on SCR_TOP
						JR      V_NORM

; ------ L_LNERASE
; Parameter dictates what to erase:
; No value/0   - Erase from cursor to end of line
; 1            - Erase from current position to start of line
; 2            - Erase entire line
L_LNERASE:  LD      HL,(VPTR)
            LD      A,(VCOL)
						LD      B,A                 ; B = VCOL
            LD      A,(VARG1)
            OR      A
            JR      Z,.eraseEnd
            DEC     A
            JR      Z,.eraseStrt
            DEC     A
            JR      Z,.eraseLine
            JR      NZ,V_NORM           ; Unknown so ignore

						; 2: Erase entire line.
.eraseLine: LD      E,B                 ; DE = VCOL (now 16 bits)
            LD      D,0
						OR      A                   ; Clear carry
						SBC     HL,DE               ; HL = Start of current line
						LD      B,0                 ; Pretend VCOL = 0 and fall into .eraseEnd

.eraseEnd:  LD      A,LNCHRS            ;
            SUB     B                   ; A = LNCHRS - VCOL giving number of characters to clear
						LD      B,A                 ; B = number of chars to clear
.loopEnd    LD      (HL),' '
            INC     HL
						DJNZ    .loopEnd
						JR      V_NORM

.eraseStrt: INC     B              ; Include character under cursor (VCOL + 1 chars)
.loopStrt:  LD      (HL),' '
            DEC     HL
            DJNZ    .loopStrt
            JR      V_NORM


; ------ L_ERASE
; Parameter dictates what to erase:
; No value/0   - Erase to end of page from current cursor
; 1            - Erase from current position to top of page
; 2            - Erase entire screen, cursor home
L_ERASE:    LD      A,(VARG1)
            OR      A
            JR      Z,.eraseDown  ; 0: cursor to end of screen
            DEC     A
            JR      Z,.eraseUp    ; 1: start of screen to cursor (inclusive)
            DEC     A
            CALL    Z,V_CLS       ; 2: entire screen
            JR      V_NORM        ; Unknown, ignore

            ; Clear from cursor to end of page
.eraseDown: LD      HL,VIDEOM+PGCHRS
            LD      DE,(VPTR)
            OR      A
            SBC     HL,DE                 ; Number of characters to clear
            LD      B,H
						LD      C,L
						EX      DE,HL
						JR      .doFill

            ; Erase from start of screen to cursor
.eraseUp    LD      HL,(VPTR)
            LD      DE,VIDEOM
            OR      A
            SBC     HL,DE                 ; HL = number of characters to clear
						INC     HL                    ; +1 to include character under cursor (VT100 spec)
            LD      B,H                   ; Count
						LD      C,L
						EX      DE,HL

.doFill:    CALL    FILLSP
            JR      V_NORM

; ------ V_LEFT
; Move one cursor position to the left.
V_LEFT:     LD      HL,(VPTR)
            DEC     HL
            LD      (VPTR),HL
						LD      HL,VCOL
            DEC     (HL)
            JR      V_ADJ

; ------ V_RIGHT
; Move the print head one character to the right.
V_RIGHT:    LD      HL,(VPTR)
            INC     HL
            LD      (VPTR),HL
						LD      HL,VCOL
            INC     (HL)
            JR      V_ADJ        ; Adjust for line wrap, page scroll etc

; ------ V_UP
; Move cursor position one line up.
V_UP:       CALL    _up
            JR      V_ADJ

_up:        LD      HL,VLINE
            DEC     (HL)
            LD      HL,(VPTR)
            LD      DE,-LNCHRS
            ADD     HL,DE
            LD      (VPTR),HL
            RET

; ------ V_DOWN
; Move down one line
V_DOWN:     CALL    _down
            JR      V_ADJ

_down:      LD      HL,VLINE
            INC     (HL)
            LD      HL,(VPTR)
            LD      DE,LNCHRS
            ADD     HL,DE
            LD      (VPTR),HL
            RET

; ------ V_ADJ
; Check the current cursor position to make sure it's in the visible window
; after a cursor move. If not then make suitable adjustments to make it
; visible.
V_ADJ:      LD      HL,VCOL
            LD      A,(HL)

            ; If the column number is negative then we've gone past the start of the line
            BIT     7,A
            JR      Z,.nounder

            ; Gone off the start of the row. Decrement the line count
            ; and add 80 to the column number. VPTR here will be OK.
            ADD     LNCHRS
            LD      (HL),A
            LD      HL,VLINE
            DEC     (HL)
            JR      .checkline

.nounder:   SUB     LNCHRS
            ; If above 80 then wrapped off the end of the line.
            JR      C,.checkline

            ; Off the end of the line. Move down
            LD      (HL),A
            LD      HL,VLINE
            INC     (HL)

            ; Adjust line number if out of screen and scroll as necessary IF WITHIN THE SCROLL WINDOW.
.checkline: LD      A,(VLINE)
            BIT     7,A
            JR      Z,.nolunder

            ; Gone off the top of the screen. Adjust line offset down.
						CALL    _down              ; Move back down 1 line (VLINE++ and VPTR += 80)
						JR      .checkline

            ; Check for dropping off the bottom of the scroll region.
.nolunder:  LD      L,A                ; Save VLINE
						LD      A,(SCR_BOT)
            INC     A
            CP      L
            JR      NZ,.noscroll       ; Can't scroll

            ; One line below the scroll region. Check whether the
            ; OLD value was within the scroll region.
            LD      A,(VOLD+2)
            CALL    isInReg
            JR      C,.noscroll       ; Carry clear = inside region!

            ; Dropped off the bottom of the scroll window. If the bottom of the screen contains the
            ; scroll
            CALL    V_SCRUP
            JR      V_UP

            ; Not going to scroll but make sure that we stay withing visible window.
.noscroll:  LD      A,(VLINE)
            CP      NUMLNS
            JR      C,.alldone

            ; Off the bottom of the screen but can't scroll.
						CALL    _up

.alldone:   CALL    V_RSTST       ; Reset state
            JR      CURS_ON

; ------ CALCVPT
; Reset the VPTR value based on the [line, column] position. This relies on
; VIDEOM being 256 byte aligned, which it is. It's always at the start of
; a 16K block/bank.
CALCVPT:    LD      A,(VCOL)
            LD      E,A
						LD      D,high(VIDEOM)   ; DE = VIDEOM+VCOL
						LD      A,(VLINE)        ; Need to shift down by 80xVLINE
            CALL    Aby80
            LD      (VPTR),HL
            RET

; ------ Aby80
; Multiply A by 80 and add DE
; Limit A *must* be less than 50 (generally it's number of rows)
; Destroys: A, HL
; Returns:  HL
Aby80:      LD    L,A       ; Save initial value
            ADD   A,A       ; x2
            ADD   A,A       ; x4
            ADD   A,L       ; x5
            LD    L,A       ; HL = A*5
						LD    H,0
            ADD HL,HL       ; *10
            ADD HL,HL       ; *20
            ADD HL,HL       ; *40
            ADD HL,HL       ; *80
            ADD HL,DE       ; Add base address
      			RET

; ------ Q_INS
; If in insert mode (VINS != 0), shift characters from VCOL..78 right by 1
; to make room for the character NORMAL is about to write at (VPTR).
; Preserves: AF (and BC/DE are safe inside V_PRT)
Q_INS:      PUSH    AF
            LD      A,(VINS)
            OR      A
            JR      Z,.done

            ; Make space for the new character on this line by moving characters right.
						LD      HL,VCOL
            LD      A,LNCHRS-1
            SUB     (HL)                  ; A = 79-VCOL(number of characters on line after cursor)
            JR      Z,.done

            ; Need to find end of line
						LD      C,A                   ; Number of characters to shift
						LD      B,0
						LD      E,A                   ; Ditto
						LD      D,B
						LD      HL,(VPTR)             ; Address of cursor location
						ADD     HL,DE                 ; HL=address of last character on line
						LD      D,H
						LD      E,L                   ; (DEST) DE = last character on line
						DEC     HL                    ; (SRC)  HL = last but one character on line
						LDDR                          ; Do the copy
.done:      POP     AF
            RET

; ------ CURS_MK
; Make a cursor character by inverting the bitmap of the current cursor location.
CURS_MK:    PUSH    AF
            PUSH    HL

            LD      HL,(VPTR)
						LD      A,(HL)             ; Character under the cursor
						LD      HL,VCURS           ; Current stored cursor
            CP      (HL)
            JR      Z,.nochange        ; Nothing to do

            ; Need to make a new bitmap cursor
            LD      (HL),A             ; Store the new cursor character
            LD      L,A
            LD      H,0

            ; Multiple by 16
            ADD     HL,HL               ; x2
            ADD     HL,HL               ; x4
            ADD     HL,HL               ; x8
            ADD     HL,HL               ; x16

            PUSH    DE
            PUSH    BC
            LD      DE,CHRSET
            ADD     HL,DE               ; HL points to the current character definition for the cursor position.
            LD      DE,CURCHR           ; Where to build the new cursor definition
            LD      B,16                ; Number of rows in the character definition
            LD      A,(VCMASK)          ; What to use to create the cursor (which bits to toggle)
            LD      C,A
.nextline:  LD      A,(HL)
            XOR     C
            LD      (DE),A
            INC     HL
            INC     DE
            DJNZ    .nextline
            POP     BC
            POP     DE
.nochange   POP     HL
            POP     AF
            RET

; ------ CURS_ON
; Write the real character to the cursor position, if the cursor is enabled.
CURS_ON:    PUSH    AF
            LD      A,(VCEN)
            OR      A
            JR      Z,_off              ; Cursor is off

            PUSH    HL
						LD      A,$FF
						JR      _curs_wr

; ------ CURS_OFF
; Write the real character to the cursor position.
CURS_OFF:   PUSH    AF
            PUSH    HL
						LD      A,(VCURS)
_curs_wr:   LD      HL,(VPTR)
            LD      (HL),A
            POP     HL
_off        POP     AF
            RET

; ------ V_CTOG
; Toggle the cursor at the current location.
V_CTOG:     PUSH    AF
						PUSH    HL
						LD      HL,(VCEN)     ; H=VMASK, L=VCEN
            LD      A,H           ; VMASK
            OR      A             ; Is VCEN==0 (Cursor disabled) ?
            JR      Z,.fin

						MAPMEM                ; Map in the video memory
            LD      HL,(VPTR)
						LD      A,(HL)        ; Character at the current location
						INC     A             ; Was (HL) == $FF (cursor currently visible)?
						LD      A,(VCURS)     ; Preload real character (flags unaffected!)
						JR      Z,.write      ; Yes ($FF) -> restore real character
						LD      A,0ffh        ; No -> draw cursor glyph ($FF)
.write:     LD      (HL),A
            CLRMEM
.fin:       POP     HL
            POP     AF
            RET

; ------- V_CENABLE
; Store the value of 'A' as the current state of the cursor for display
V_CENABLE:  OR       A
            LD       (VCEN),A
            JR       Z,CURS_OFF

            ; Enable the cursor at the current location.
            CALL     CURS_MK
            JR       CURS_ON

            ; DSEG
APPPAGE:    DB      20h        ; The memory page that should be restored at the end of an operation (usually V_PTR)
VPTR        DW      VIDEOM     ; Pointer to cursor location
VLINE       DB      0          ; Line number
VCOL        DB      0          ; Col position

VCURS       DB      0          ; Character that appears under the cursor
VCEN        DB      1          ; NOT Zero, show cursor
VMASK       DB      1          ; If zero the ISR must do nothing
VINS        DB      0          ; If '1' then insert mode
VCMASK      DB    $FF          ; What to use to create a cursor

CATTR       DB      0          ; Value to OR into characters written to screen. 80h to set inverse video.

; Save cursor position at start of print operation.
VOLD        DW      VIDEOM,0

; Saved copy of VPTR and [VLINE,VCOL]. Initialised to home.
VSAVED:     DW      VIDEOM,0

ARGPTR      DW      VARG1      ; Pointer to current modifier.
VARG1       DB      1          ; First modifier in an escape sequence
VARG2       DB      1          ; Second modifier in an escape sequence

; Define the scroll region with precalculated values for scrolling.
SCR_TOP     DB      0
SCR_BOT     DB      NUMLNS-1
SCR_MTOP    DW      VIDEOM            ; First byte in the scroll region
SCR_MBOT    DW      LASTBYTE          ; Last byte in the scroll region
SCR_LASTL   DW      LASTBYTE-LNCHRS+1 ; Start of last line
SCR_MSZ     DW      PGCHRS-LNCHRS     ; Number of bytes to DMA to scroll the region

; Sequence decoding is via a simplified state machine. The state is
; stored in VSTATEV as a pointer to the state handler routine which
; will be one of:
; NORMAL:     Normal character processing
; P_ESC:      Escape key pressed
; P_CSI:      Seen ESC [
; P_CSIQ:     Seen ESC [ ?
VSTATEV     DW      NORMAL
