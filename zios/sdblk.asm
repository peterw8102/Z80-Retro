; Wrapper around SD access to allow efficient 128 byte read/writes within 512 byte sectors. This
; is a specific optimisation to help with CP/M implementations. This blocking and de-blocking
; was originally done directly in the BIOS however that reduces the size of the TPA. By moving it
; here there that overhead is removed from application code space AND the additional meory available
; to the supervisor allows caching more data. Specifically two cached sectors allows file
; copies to be much more efficient.
import defs.asm
import config.asm
import pcb_def.asm

IS_DEBUG EQU 0
IS_TRACE EQU 0

      extrn  SD_INIT,SD_RBLK,SD_WBLK,SD_PRES,SD_SEL,SDMPADD,ADD8T16

      public SD_BKRD,SD_BKWR,SD_PRG,SD_STAT,SD_CINV,ENDBLK

      ; --------------- DEBUG SYMBOLS --------------
if IS_DEBUG || IS_TRACE
      extrn  PRINT,PRINT_LN,NL,RESINP
      extrn  WRITE_D,WRITE_8,WRITE_16,INHEX,INHEX_2,INHEX_4
      public CACHE,META,LRU,DIRTY
endif

      CSEG

; --------- HLDE contains the virtual drive and offset in 128 byte blocks:
;   +------------+------------+------------+------------+
;   |  virtdisk  |  Not Used  | N |<---15 bit offset--->|
;   +------------+------------+------------+------------+
; Unlike the native calls the offset in this case is in 128 byte CP/M
; like sectors and needs to be divided down to get to a 512 byte block
; INPUTS: HLDE   - Sector address
;
; The output buffer must have been set with a call to A_DSKDM
SD_BKRD:  ; Translate the logical address into an SDCard address we can use.
          LD     B,0        ; It's a read operation so need the data.
          CALL   prep

          ; Get the right block into a buffer area. BC points to the loaded
          ; block on return.
          CALL   primebuf
          RET    NZ         ; Read error: A = 1 (it used to be ignored and data
                            ; from another sector was returned)

          ; Write the data to the application address space.
          CALL   cpout
          XOR    A          ; Z and A = 0: success
          RET

; --------- HLDE contains the virtual drive and offset in 128 byte blocks:
;   +------------+------------+------------+------------+
;   |  virtdisk  |  Not Used  | N |<---15 bit offset--->|
;   +------------+------------+------------+------------+
; Unlike the native calls the offset in this case is in 128 byte CP/M
; like sectors and needs to be divided down to get to a 512 byte block
; INPUTS: HLDE   - Sector address
;         B      - 00: deferable write,
;                  01: non-deferable (directory) write - purge data
;                  02: first write to unallocated block (no read required)
;
; The values in B is the CP/M BIOS write mode parameter (passed in 'C'
; in the BIOS call). I don't know how to deal with 02 at the moment. What
; I think CAN happed, but not yet, is that a value of 00 doesn't require
; immediate disk writes so can lazy write when cache page is required
; but also purge all pages when B=01
;
; The output buffer must have been set with a call to A_DSKDM
SD_BKWR:  ; Translate the logical address into an SDCard address we can use.
          CALL   prep

          ; Get the right block into a buffer area. BC points to the loaded
          ; block on return.
          CALL   primebuf
          RET    NZ            ; Error reading or freeing a slot: A = 1

          ; BC points to the data currently held on the SDCard. Overlay our 128 bytes
          CALL   cpin

          ; Mark this cache page dirty
          LD     A,(SLOT)
          CALL   MARK

          ; Purge data to disk. NOTE: This may seem inefficient at the moment
          ; but I'm aiming for a write cache model to avoid CP/M writing the
          ; same sector to the SDCard 4 times to write each of the 4 contained
          ; 128 byte CP/M sectors.
          LD     A,(WRT_MDE)
          DEC    A             ; If it was 1 then purge.
					JR     Z,SD_PRG      ; Returns the write result (A=0 ok, 1 error)
          XOR    A             ; Z and A = 0: success
          RET

; -------- MARK --------
; Mark the cache page referenced in A as DIRTY by setting the matchng
; byte in the DIRTY array.
MARK:     PUSH   HL
          LD     HL,DIRTY
          CALL   ADD8T16
          LD     (HL),1         ; Set dirty flag
          POP    HL
          RET


; -------- SD_PRG --------
; Walk through all cache pages and write any that are dirty out
; to the appropriate SDCard. If 'A' contains a non-zero value then
; also discard all cached data from memory and force reload from
; disk.
; INPUTS: A - if non-zero then ALSO flush all data from the cache
;             and force a reload from the device.
; OUTPUT: A = 0 and Z if everything was written; A = 1 and NZ if a write
;         failed (those pages stay marked dirty).
SD_PRG:   PUSH    AF
          LD      HL,IDX
          LD      DE,DIRTY
          LD      BC,NUMSECT << 8   ; B = count, C = 0: no errors
_nxtdrt:  LD      A,(DE)
          OR      A
          CALL    NZ,DOPURG   ; HL points to IDX entry,
          JR      Z,_prgok    ; Z: not dirty, or written successfully
          LD      C,1         ; The write failed: remember it
_prgok:   INC     HL          ; Next IDX
          INC     HL
          INC     HL
          INC     HL
          INC     DE          ; Next DIRTY flag
          ; And go aroubd again
          DJNZ    _nxtdrt
          POP     AF
          OR      A
          JR      Z,_prgret   ; Don't invalidate the cached data

          ; Invalidate all stored data and force reload from device.
          PUSH    BC          ; C = write result (the LDIRs clobber it)
          LD      HL,META
          LD      DE,META+1
          LD      (HL),2
          LD      BC,METASZ * NUMSECT - 1   ; Was N: wrote one byte too many (into LRU)
          LDIR

          ; Pages that could not be written are dropped: they no longer
          ; belong to any sector and must not be written later.
					; Clear DIRTY and CACHE together in one LDIR
					;    REQUIRESL DIRTY sits right before CACHE - don't change order!
          ; Clear entire cache area to zero so there's no data laying around
          LD      HL,DIRTY
          LD      DE,DIRTY+1
          LD      (HL),0
          LD      BC,NUMSECT + (SECTSZ * NUMSECT) - 1   ; Was N: wrote one byte too many
          LDIR
          POP     BC
_prgret:  LD      A,C
          OR      A
          RET

; -------- SD_STAT --------
; Copy out the disk stats to the buffer provided (if not null).
; INPUTS:  HL  - Points to buffer to receive stats (or zero for no copy)
;          B   - if not zero then clear the stats after the copy
; HL,A not preserved
SD_STAT:  LD      A,L
          OR      H
          JR      Z,.nocopy

          ; Copy stats to the buffer pointed to by HL
          LD      DE,ST_READ
          EX      DE,HL
          PUSH    BC
          LD      BC,ENDSTAT-ST_READ
          LDIR
          POP     BC

.nocopy:  LD      A,B      ; Clear stats?
          OR      A
          RET     Z        ; No clear required

          XOR     A
          LD      HL,ST_READ
          LD      B,ENDSTAT-ST_READ
.clr      LD      (HL),A
          INC     HL
          DJNZ    .clr
          RET



; -------- SD_CINV --------
; Invalidate the cache entry holding this sector (if any). Used after a
; direct write (services 15/16) so the cache does not keep returning the old
; version of the sector.
; INPUTS:  A    - Physical SDCard
;          HLDE - Absolute sector
; Preserves BC, DE and HL.
SD_CINV:  PUSH    BC
          PUSH    DE
          PUSH    HL
          LD      (SDCARD),A
          LD      (SECTOR),DE
          LD      (SECTOR+2),HL
          LD      HL,META
          LD      C,NUMSECT
_cinxt:   PUSH    HL
          LD      DE,SDCARD
          LD      B,TESTSZ
_cicmp:   LD      A,(DE)
          CP      (HL)
          JR      NZ,_cino
          INC     DE
          INC     HL
          DJNZ    _cicmp
          POP     HL
          LD      (HL),2      ; Card 2: never matches
          PUSH    HL
          LD      A,NUMSECT   ; If still dirty (an earlier write failed) drop it:
          SUB     C           ; the direct write is the good version and the
          LD      HL,DIRTY    ; old one must not be written over it
          CALL    ADD8T16
          LD      (HL),0
_cino:    POP     HL
          LD      DE,METASZ
          ADD     HL,DE
          DEC     C
          JR      NZ,_cinxt
          POP     HL
          POP     DE
          POP     BC
          RET

; ----- PURGONE  ------
; Purge data in page 'A'. Data is written to the SDCard and the DIRTY flag cleared
; INPUTS: HL   - Points to the dirty flag
;         A    - Cache page number
; OUTPUT: Z set on success (DIRTY[A] cleared); NZ on write failure.
;         All registers preserverd.
PURGONE:
					EX     DE,HL     ; DE = DIRTY[A]
          LD     HL,IDX
					RLCA              ; SLOT# Ax2
					RLCA              ; SLOT# Ax4
          CALL   ADD8T16    ; HL=Get the IDX slot. HL points to the pointers to the data we want

					; At this point:
					;   HL = IDX[A]
					;   DE = DIRTY[A]
					; Drop through to DOPURG

; -------- DOPURG --------
; Purge cache page 'C' to SDCard.
; INPUTS:  HL  - Points to IDX entry
;          DE  - Points to the dirty marker which needs to be cleared
; OUTPUT:  Z set on success (DIRTY cleared); NZ on write failure.
; Preserves: BC, DE, HL (clobbers AF)
DOPURG:   PUSH    BC
          PUSH    DE
          PUSH    HL

          LD      E,(HL)         ; Load META data pointer from IDX
          INC     HL
          LD      D,(HL)
          INC     HL
          LD      C,(HL)         ; Load CACHE data pointer from IDX+1
          INC     HL
          LD      B,(HL)
          EX      DE,HL          ; HL: Meta data pointer, BC: Cache data pointer
          CALL    PURGE
          POP     HL
          POP     DE
          JR      NZ,_dpfail     ; If the write failed the page stays dirty
          LD      (DE),A         ; the error ignored: the data was lost)
_dpfail:  POP     BC
          RET

; -------- PURGE --------
; Write the 512 byte buffer pointed to by BC (CACHE[]) to the sector address
; pointed to by HL (META[]). Purge dirty data to the SDCard for a single
; cache entry.
; INPUTS: DE    - Address of data
;         HL    - Points to the meta data block (SDCard number then 4 byte sector address)
; OUTPUT:
; Registers NOT preserved
PURGE:   LD     A,(HL)    ; SDCard number
         CALL   SD_SEL    ; And select it...

				 EX     DE,HL
				 LD     HL,ST_WRITE
         CALL   INC64
         EX     DE,HL

				 ; Load the SDCard address
         INC    HL
         LD     E,(HL)    ; Low 16 bits of SDCard sector address
         INC    HL
         LD     D,(HL)
         INC    HL
         LD     A,(HL)    ; High 16 bits of SDCard sector address
         INC    HL
         LD     H,(HL)
				 LD     L,A
         JR     SD_WBLK

; ---- cpout / cpin
; Copy 128-byte CP/M record between CACHE[SLOT]+SCT_OFF and mapped application DMA buffer.
; Size: 38 bytes combined (was 62 bytes — saves 24 bytes!)
cpout:  CALL   _cpst
        LDIR                 ; Copy the data
        RET

cpin:   CALL   _cpst
        EX     DE,HL         ; Change direction
        LDIR                 ; Copy the data
        RET

_cpst:  BANK    1,(DMA_PAGE)    ; Map DMA page into bank 1
        BANK    2,(DMA_PG2)     ; Map next page into bank 2 (handles 16K boundary crossing)
        LD      BC,(SLOTADD)
        LD      A,(SCT_OFF)
        CALL    calcoff         ; HL = SLOTADD + (SCT_OFF * 128)
        LD      DE,(DMA_ADDR)   ; DE = application DMA buffer address
    		LD      BC,APPSZ        ; Number of bytes to copy
        RET

; ----- prep -----
; Split out the data in HLDE into the information needed by this call and
; store in working data area (SCT_OFF, SDCARD, SECTOR+4). These values are also
; returned in registers:
; INPUTS: HLDE   - Sector address
;         B      - 00: deferable write or a read,
;                  01: non-deferable (directory) write - purge data
;                  02: first write to unallocated block (no read required)
; OUTPUT: HLDE:  - SDCard 512byte sector address
;         A:     - The physical SDCard number
prep:     LD     A,B
          LD     (WRT_MDE),A  ; Save the write mode
          LD     A,11b
          AND    E         ; This tells us the 128 byte offset into a 512K sector we need
          LD     (SCT_OFF),A

          ; Divide the 15 bit blk address by 4 to get the sector offset address.
          LD     A,E
          SRL    D
          RRA
          SRL    D
          RRA
          LD     E,A

          ; Convert to an ABSOLUTE address we can use to access
          ; the SDCard.
          CALL   SDMPADD
          LD     (SDCARD),A     ; Which SDCard
          LD     (SECTOR),DE    ; The sector within that SDCard
          LD     (SECTOR+2),HL  ; The sector within that SDCard

          RET


; -- primebuf
; Try and locate the requested SDCard page in the cache. If it 's
; there reuse otherwise load the block into the least recently
; used block.
; INPUTS:   HLDE - Absolute sector number required
;           A    - The SDCard number (0 or 1)
; OUTPUTS:  BC   - Address of the loaded block (also SLOTADD)
; Returns A = 0 and Z when the block is ready; A = 1 and NZ on error.
primebuf:  CALL    getslot         ; BC receiving buffer address
           JR      C,_pberr        ; Could not free a cache slot
           LD      (SLOTADD),BC    ; The cached block address

           JR     Z,_pbmiss
           XOR    A                ; Already loaded
           RET

           ; If the access mode is '2' then no need to do a
           ; read before write.
_pbmiss:   LD      A,(WRT_MDE)
           CP      2             ; Write to new block
           JR      NZ,_loadchc

           ; Fill new cache block with zeroes and return
           LD     HL,ST_CLN   ; Increment the clean counter.
           CALL   INC64
           LD     H,B         ; The slot address.
					 LD     L,C
           LD     D,H
           LD     E,L
           LD     (HL),0
           INC    DE
           LD     BC,511      ; Size of buffer excluding last byte
           LDIR               ; Clear
           XOR    A
           RET

           ; Select the correct SDCard for the read operation
_loadchc:  LD      A,(SDCARD)
           CALL    SD_SEL

           ; Update read stats
           LD      HL,ST_READ
           CALL    INC64

           ; Buffer address is in BC. Need the SDCard address
           LD      DE,(SECTOR)
           LD      HL,(SECTOR+2)

           CALL    SD_INIT
           CALL    SD_RBLK         ; Get the SDCard data
           RET     Z               ; A = 0: success

           ; The read failed. The entry used to stay tagged with the new
           ; sector while holding another sector's data, and later accesses
           ; took it as valid. Invalidate it (card 2 = never matches).
           LD      A,(SLOT)
					 LD      B,A
					 ADD     A,A             ; x2
					 ADD     A,A             ; x4
					 ADD     A,B             ; x5
           LD      HL,META
           CALL    ADD8T16
           LD      (HL),2
_pberr:    XOR     A
           INC     A               ; NZ: error
           RET

; ------- getslot -------
; Find a slot in the cache to be used for new data.
; EITHER:
;   The requested address is already in the cache so return that page
; OR
;   Use the least recently accessed cache page for the data
;
; INPUT:  A     - Physical SDCard target
;         SDCARD/CECTOR
;               - Retrieved from memory
; OUTPUT: BC    - Address of the 512 byte buffer to be used
getslot:  CALL  _chkcach
          RET   NZ         ; Found. BC already set

          ; Reuse an existing slot. Choose by the contents of the
          ; LRU array. The entry with the highest value is the least
          ; recently used.
          CALL  cycslt
          RET   C          ; Error writing the page that was to be reused

          ; At this point 'A' is the best slot to re-use
          ; Copy the current target into this slots meta data area
          CALL  cpymeta    ; A preserved
          CALL  up_lru

          LD    A,(SLOT)
          CALL  getent
          XOR   A          ; Z: needs loading. Carry = 0
          RET

; ----- cycslt -----
; Pick highest-LRU slot; if dirty, purge it. If purge fails, demote its LRU to 0
; (keeping it dirty) and try the next-oldest slot (up to NUMSECT attempts).
; OUTPUT: A = chosen slot (also in SLOT), Carry clear; or Carry set if all slots unpurgeable.
cycslt:   PUSH  HL
          PUSH  DE
          PUSH  BC

					LD    A,NUMSECT  ; Max attempts. If we exceed this then all slot are both dirty and can't be purged.
					LD    (CY_MAX),A ; Save the try counter.

					; Pass 1: find overall highest-LRU slot
_cytry:   LD    HL,LRU
					LD    DE,$0000   ; D = max LRU seen (0), E = current slot (0)
          LD    C,E        ; Best slot so far
          LD    B,NUMSECT  ; Number of slots to test
_nxtlru:  LD    A,(HL)
          CP    D          ; Is this value >= max so far?
          JR    C,_wrs     ; Not as good as the one we already have
          LD    C,E        ; Choosing this one
          LD    D,A        ; And store the max value
_wrs:     INC   HL         ; Next LRU entry
          INC   E          ; To this slot number
          DJNZ  _nxtlru    ; And compare with the next entry
          LD    A,C        ; Return the slot to use in A
          LD   (SLOT),A    ; Store for later

          ; Check to see whether this slot is DIRTY and purge if necessary.
          LD    HL,DIRTY
          CALL  ADD8T16
          LD    A,(HL)     ; Get the dirty flag
          OR    A
          LD    A,C        ; Get the slot back into A
          CALL  NZ,PURGONE ; Try to flush dirty slot (returns Z if clean/flushed)
          JR    Z,_cyok

					; Purge failed -> demote this slot's LRU to 0 (leave DIRTY set!) and try next slot
					LD    A,(SLOT)   ; Make the failed page the most recently accessed so it
					CALL  up_lru     ; doessn't show up in the next search
          LD    HL,CY_MAX  ; Can we go around again?
          DEC   (HL)
					JR    NZ,_cytry  ; Try next-oldest slot (up to 8 attempts)

          ; Tried 8 times so every slot will have been checked. Can't find anything
					; suitable. All pages dirty and purge fails.
          POP     BC
          POP     DE
          POP     HL
          SCF               ; Carry = 1 (error: no reusable slot)
          RET

_cyok:    POP     BC
          POP     DE
          POP     HL
          LD      A,(SLOT)
          OR      A               ; Carry = 0
          RET

; ----- cpymeta -----
; Copy the current target into one of the cache meta data slots. This is
; used when a new slot has been chosen for the data.
; INPUT:   A - Slot number
; All registers preserved except FLAGS.
cpymeta:  PUSH HL
          PUSH DE
          PUSH BC
					LD   B,A      ; Slot number (saved)
					ADD  A,A      ; Slotx2
					ADD  A,A      ; Slotx4
					ADD  A,B      ; Slotx5
          LD   HL,META
					CALL ADD8T16  ; Offset into META table for this slot
					LD   A,B      ; Get the slot number back
_docpy:   EX   DE,HL
					LD   HL,SDCARD
          LDI            ; Copy the 5 bytes
          LDI
          LDI
          LDI
          LDI
          POP  BC
          POP  DE
          POP  HL
          RET


; ----------- up_lru
; Update the LRU list. Increment all cache LRU values EXCEPT the one
; referenced in A (which is cleared to zero).
; INPUT: A - Slot number to clear
; Register not maintained: A
up_lru:   PUSH  HL
          PUSH  BC
          LD    HL,LRU

          ; Clear the slot to be used (set to FF)
          CALL  ADD8T16
          PUSH  HL          ; Keep the address of the currently used slot

          ; Increment all LRU entries
          LD    HL,LRU
          LD    B,NUMSECT
nxtlru:   INC   (HL)
          JR    NZ,_lruok   ; Do not wrap from FF to 0: an unused page would
          DEC   (HL)        ; suddenly look like the most recent
_lruok:   INC   HL
          DJNZ  nxtlru
          POP   HL
          LD    (HL),0

          POP   BC
          POP   HL
          RET

; ----- _chkcach -----
; Look for the SDCARD/SECTOR address in the cached slot.
; INPUTS: None
; OUTPUT: BC       - address of buffer to use
;         A & Z    - Z (set) if no entry in the cache, NZ if found.
_chkcach:  LD   B,NUMSECT   ; Number of cached sectors
           LD   C,0         ; Which cache entry is being used?
           LD   DE,META
_nxtent:   PUSH BC          ; Reuse BC
           LD   B,TESTSZ    ; Number of bytes to check
           LD   HL,SDCARD   ; Test pattern to repeat
_nxtb:     LD   A,(DE)
           CP   (HL)
           INC  DE
           INC  HL
           JR   NZ,_miss
           DJNZ _nxtb

           ; If we get here then the target slot is in this
           ; cache entry so won't need to load. Don't need to
           ; change the cache values but need to update the
           ; correct LRU and stats.

           ; Update cache hit stats
           LD   HL,ST_HITS
           CALL INC64

           POP  BC       ; Get the slot number stored in C
           LD   A,C
           LD   (SLOT),A ; Store for later

           CALL up_lru

           ; Get the address of the slot we're using. Need to return
           ; this in BC.
           LD   A,C
           CALL getent

           ; Clear the Z flag for the return result (cache miss)
           LD   A,1
           OR   A
           RET

; Wasn't this cache entry so try the next
; Advance DE by remaining B bytes to reach start of next META entry!
; (Since METASZ == TESTSZ, DE + remaining B == next entry)
_miss:     DEC  B           ; Note: INC DE already ran once after the mismatching byte
           LD   A,B
					 EX   DE,HL
					 CALL ADD8T16     ; HL = next META entry
					 EX   DE,HL
           POP  BC          ; Any more meta data slot available?
           INC  C
           DJNZ _nxtent

           ; Get to here then there's no match in the cache
           XOR   A          ; Return zero for cache miss
           RET

; ----- getent -----
; Get the address of the cache slot we're using. Need to return
; this in BC. Slot number is in A. BC = $200 x A
; INPUT:   A - Slot number
; OUTPUT  BC - Address of the start of the slot
; A NOT preserved.
getent:    LD   BC,CACHE
					 ADD  A,A      ; Ax2 = SLOTx2 to get to 512 bytes
					 ADD  A,B      ; Add to upper byte of base CACHE
					 LD   B,A      ; BC points to start of buffer
					 RET

; -- calcoff
; Return HL as the offset into the blkbuf of the currently selected sector.
; INPUT  A  - offset
;        BC - address of source data
; OUTPUT HL  - Calculated buffer offset.
; A, HL not preserved
calcoff:    LD    HL,0
            AND   03h
            RRCA
            RR    L
            RRCA
            RL    H
						ADD   HL,BC
            RET

; -- INC64
; Increment the 64 bit number pointed to by HL
; INPUT  HL -  pointer to the number
; OUTPUT HL not preserverd, all otther registers not touched.
INC64:      INC   (HL)
            RET   NZ
						INC   HL
						INC   (HL)
            RET   NZ
						INC   HL
						INC   (HL)
            RET   NZ
						INC   HL
						INC   (HL)
            RET






; SDCard addressing is a 32 bit number with the following format:
;   +------------+------------+------------+------------+
;   |  virtdisk  |  Not Used  | N/U |<--13 bit offset-->|
;   +------------+------------+------------+------------+

; Meta data for each cached sector. There can be any number of these.
; For now there are 2 (=1KB)
NUMSECT  EQU   8    ; Number of cache blocks.
METASZ   EQU   5    ; 5 per meta cache entry
TESTSZ   EQU   5    ; 5 of which are the address identifier
SECTSZ   EQU   512  ; Size of the SDCard sector (should never change!)
SECINC   EQU   SECTSZ >> 8     ; Sector size / 256
APPSZ    EQU   128  ; Number of bytes in an application block

; Working space for new requests being processed
WRT_MDE  DB    0    ; 0: deferable, 1=non-deferable, purge data
SLOT     DB    0    ; Which cache slot is being used for this request
CY_MAX   DB    0    ; cycslt work: highest LRU seen among clean pages
SLOTADD  DW    0    ; The address of the cached block currently being processed
SCT_OFF  DB    0    ; Offset into the 512 byte sector from which to return 128 bytes

; SDCARD and SECTOR will contain the values for the currently executing
; operation. They are not preserved and are only working values. NOTE
; these two values MUST stay together in this order to match the layput
; of the cache metadata entries.
SDCARD   DB    0    ; Which SDCard to read from
SECTOR   DW    0,0  ; Sector address (512 byte) within that SDCard

CHC_WK   EQU   SECTOR   ; Reuse SECTOR to hold a pointer into cache during purge ops
META_WK  EQU   SECTOR+2 ; And a temporary pointer into the meta data area


; IDX: Set of pointers to each set of cache data information. Each entry in
; this array comprises the following data:
;   Dirty flag
;   Pointer to META data
;   Pointer to CACHE data
; 5 bytes in total
t_cache    DEFL  CACHE
t_meta     DEFL  META
IDX:       REPT NUMSECT
           DW   t_meta        ; Pointer to the associated meta data entry
           DW   t_cache       ; Pointer to this cache entry

t_meta     +=   METASZ
t_cache    +=   SECTSZ

           ENDM



; The cache metadata. Format is:
;   +------------+------------+------------+------------+------------+
;   |  SDDisk    | <--------- 32 bit SDCard Sector Address --------> |
;   +------------+------------+------------+------------+------------+

META     DC    NUMSECT*TESTSZ,2 ; A disk value of 2 means this is never matched on a cache lookup

; ----------------------------------------------------------
; LRU list. This is implemented as follows:
; + There is one byte cache block
; + Initialised to zero
; + On each cache page allocation, all bytes are incremented AND
; + The byte representing the used location is cleared to zero
; In this way the cache entry with the highest LRU number is the least
; recently used and will be next used. The LRU byte values should never
; exceed the number of cache pages.
LRU      DC    NUMSECT,0

; DIRTY: One byte for each cache page. Zero means no writes, non-zero means
; writes have been made to the cache entry but nothing has been written
; to the SDCard. When a page has been written the matching dirty bits
; should be cleared.

; NOTE!!!! The code is optimised such that DIRTY must be immediately
; followed in memory by CACHE. Don't put anything in-between these defs.
DIRTY    DC    NUMSECT,0

; The cache data itself
CACHE    DEFS  NUMSECT*SECTSZ ; buffer to receive a single 512B block

ENDBLK   EQU   $

; Keep some stats
ST_READ  DEFW  0,0
ST_WRITE DEFW  0,0
ST_HITS  DEFW  0,0
ST_CLN   DEFW  0,0
ENDSTAT  EQU   $

  END
