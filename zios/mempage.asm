import defs.asm
import config.asm
import pcb_def.asm

; Responsible for mapping available memory (RAM) pages to processes. There are
; currently 32 pages and a global map of used pages. Each process knows which
; pages have been allocated.


        public P_ALLOC,P_FREE,P_RES,P_MIN,_pages
        extrn  ADD8T16

        ; ----- DEBUG -----
        extrn  PRINT,PRINT_LN,WRITE_8,NL

; ------- P_RES
; Force reserve of a specific page.
; A: Contains the page number to reserve.
P_RES:    PUSH    HL
          PUSH    BC
          PUSH    AF
          CALL    _getpg
          JR      C,_badpg1
          ; Set the bit
          LD      C,A
          LD      A,(HL)
          OR      C           ; Set the bit
          LD      (HL),A      ; Store back
_badpg1:  POP     AF
          POP     BC
          POP     HL
          RET


; ------ P_MIN
; Set the minimum usable page number for applications. All RAM pages lower
; than this limit are pre-reserved.
; INPUT  A  - Minimum page number that can be allocated. RAM pages so
;             20 is the first RAM page.
P_MIN:    DEC    A
          CP     1Fh
          RET    Z
          CALL   P_RES
          JR     NZ,P_MIN
          RET

; ------- P_ALLOC
; Search the available page map for the first available page and
; return the page number.
;
; The allocated page number is returned in A
;
; If there are no free pages then return 00 and set the C flag.
P_ALLOC:  PUSH    BC
          PUSH    HL
          LD      HL,_pages
          LD      B,4         ; B: count, C: base page in the current byte
          LD      C,RAM_PG_0  ; C: First page in the current byte
_lp:      LD      A,(HL)
          INC     A           ; If this is zero then all pages have been allocated.
          JR      NZ,_fndblk

          ; All pages in this byte allocated so move on.
          LD      A,8
          ADD     C
          LD      C,A
          INC     HL
          DJNZ    _lp

          ; If we get here then there are no available pages.
_err:     POP    HL
          POP    BC
          XOR    A
          SCF                 ; Set the C to indicate error
          RET

          ; There's a page available in this byte. Which one? Find the first zero
          ; bit, set it and return the page number this represents.
          ;   C: contains the lowest page number in this byte
_fndblk:  PUSH    HL             ; Make HL available as working registers
          LD      L,(HL)         ; Flag byte
          LD      H,$80          ; Bit mask, set MSB
          LD      B,8            ; Number of bits to test
_nxtbt:   LD      A,H
          RLCA
          LD      H,A
          AND     L              ; If zero then this bit represents a free page
          JR      Z,_fndpg

          ; Not this page.
          INC     C              ; Page number
          DJNZ    _nxtbt         ; Test bit
          POP     HL
          JR      _err           ; Shouldn't get here but treat as no available memory

          ; Found a free page. Change the bit mask and save.
_fndpg:   LD      A,H            ; Get the mask back
          OR      L              ; Set bit for allocated page
          POP     HL
          LD      (HL),A         ; Save modified mask
          LD      A,C            ; Get the allocated page number
          OR      A              ; Clear carry flag
          POP     HL
          POP     BC
          RET

; ------------ P_FREE
; Free a page number. Page to free is in A. Need to find the right bit. Use page number to
; find the correct byte.
P_FREE:   PUSH    HL
          PUSH    BC
          CALL    _getpg
          JR      C,_badpg2
          ; Set the bit
          CPL                 ; Complement the mask
          LD      C,A
          LD      A,(HL)
          AND     C           ; Clear the bit
          LD      (HL),A      ; Store back
_badpg2:  POP     BC
          POP     HL
          RET


; ------------ _getpg
; Calculate the byte location and bit mask for a specific page number.
; INPUT:  A   - the page number
; OUTPUT: A   - Bitmask - '1' in the bit that represents the requested page
;         HL  - Points into _pages to the byte containing the relevant bit
;
; No registers saved.
_getpg:   SUB     RAM_PG_0
          RET     C               ; Invalid page. Return with carry
          CP      20h             ; Number of pages supported
          CCF                     ; Complement carry flag
          RET     C               ; Out of range
          LD      C,A
          ; Divide by 8 to find byte
          AND     $F8             ; Clear lower three bits
          RRCA
          RRCA
          RRCA
          LD      HL,_pages
          CALL    ADD8T16         ; HL now points to the correct byte.

          ; Now the lower three bits of the page number map to the bit.
          LD      A,0111b
          AND     C               ; A=bit number within the byte references by HL
          LD      B,A
          LD      A,1
_shft:    RLCA
          DJNZ    _shft

          ; Now A contains a single '1' identifying the bit representing the requested page.
          OR      A               ; Clear carry flag
          RET

; ------------ _PGCALC
; Take a 16 bit address in application space and translate that into a block number (0-3)
; and a 16 offset. Arrange for the 16 bit offset to point into a block one address. This
; then allows us to map the application space page into block one regardless of where it
; is in the application space.
; HL - load address. Translate into an offset  and return the offset in HL
; Return:
; A  - The block number (0-3) in application space
; HL - The adjusted offset into that page, mapped as though in block 1.
; DE - WORKING SPACE, NOT SAVED!!
_PGCALC:  LD    A,H
					AND   3Fh        ; Mask off the upper 2 bits to get offset into block in A
					OR    A,40h      ; Force into block 1 (0x4000..0x7FFF). Want this into H and previous H into A

					LD    D,A        ; Swap H and A using D as a temporary store
					LD    A,H        ; Get the original upper bits back
					LD    H,D        ; And restore the mapped version
          RLCA             ; The upper 2 bits are the block number.
          RLCA
          AND   03h        ; A now contains the block number.
          RET

; ------------ P_ADJ
; Take a 16 bit address in application space and translate that into a page number and an offset.
; HL - load address. The upper 2 bits will be the Z80 16K block number (0-3) and the lower
;      bits the offset into that block return the offset in HL.
; Return:
; A  - The actual physical page number to be mapped
; HL - The adjusted offset into that page
; DE - WORKING SPACE, NOT SAVED!!
P_ADJ::   CALL  _PGCALC

          ; A is the logical block number in application space. Translate that in a RAM
          ; page number.
          LD    D,high(PG_MP)
          LD    E,A      ; Monitor memory is linked from 2000h so won't cross a 256 byte boundary.
          LD    A,(DE)   ; A now contains the physical memory page number containing the input address (HL)
          RET

; ------------ P_ADJX
; Take a 16 bit address in application space and translate that into a pair of
; page numbers and an offset. The two page numbers are:
;    D: The page number in which the mapped address resides
;    E: The next page number after the value in D
; Note that if the address mapped is in application block 3 then D will contain the last page
; in the application space and E will be page 0 so that standard 16t bit wrapping is correctly
; handled.
; HL - load address. The upper 2 bits will be the Z80 16K block number (0-3) and the lower
;      bits the offset into that block return the offset in HL.
; Return:
; E  - The physical page number that contains the input (HL) address
; D  - The page that maps to the _next_ block
; HL - The adjusted offset into that page
P_ADJX::  CALL  _PGCALC

					; HL is the offset address and needs to be preserved and returned.
					EX    DE,HL    ; HL is now free

	        ; A is the logical block number. Use as index into PG_MP which is
					; linked to address 0xC000 (which must not be changed!). See warning in
					; pcb.asm
					LD    H,high(PG_MP)
          LD    L,A      ; HL is now the correct index into PG_MP
          LD    A,(HL)   ; A now contains the physical memory page number containing the input address (HL)
					INC   L
					RES		2,L      ; Wrap if we were in block 3
					LD    H,(HL)   ; The page number of the next block.
					LD    L,A      ; The page number of the target block.

					EX    DE,HL    ; Get the registers back where we want them
          RET

; ------------- PGRESTX
; Restore page 1 and 2 to the application space. Used after extended instructions that have to map
; two pages to deal with page boundarys.
P_RESTX:: BANK  2,(PAGE_MP+2)

; ------------- PGREST
; Restore page 1 to the application space.
P_REST::  BANK  1,(PAGE_MP+1)
          RET

; ------------- PGMAP
; HL - load address. Translate in a page and offset then load that page into board page 1 and 2
;      return the offset in HL
; A returns the page mapped.
P_MAP::   PUSH  DE
          CALL  P_ADJ    ; Returns the target page number in A
          BANK  1        ; which we map to bank 1
          POP   DE
          RET

; ---- P_MAPX
; Same as PGMAP but also places the *next* application space page into bank 2. Use this if
; operations could cross a 16K page boundary.
; INPUT:   HL - address in application space
; OUTPUT:  HL - mapped address to use within supervisor map
P_MAPX::  PUSH  DE
          CALL  _PGCALC  ; HL: Adjusted address, A the 16K application block number to map (0-3)
          PUSH  AF
          LD    DE,PAGE_MP
          PUSH  AF
          ADD   E
          LD    E,A      ; Monitor memory is linked from 2000h so won't cross a 256 byte boundary.

          LD    A,(DE)   ; DE is now the address of the PAGE_MP for the addressed page in application space
          BANK  1

          POP   AF
          CP    3
          JR    NZ,_noov
          LD    DE,PAGE_MP-1

_noov:    INC   DE
          LD    A,(DE)
          BANK  2

          POP   AF        ; AF includes the logical bock number (0-3)
          POP   DE
          RET

         DSEG

; Map of pages that have been allocated and are in use by the current application. Each
; page is represented by a bit in this map, currently supporting 32 pages (512KB), the
; base memory. If a bit is zero then the page is available, 1: the page has already
; been allocated. The bit number must have 20h added (first RAM page is 20h)
_pages: DB   0,0,0,0


        END
