import ../zlib/defs.asm

; Functions for reading and writing to/from an SDCard. Currently only cards up
; to 2GB are supported. The SDCards is connected/accessed via the SPI interface.
;
; Note that this library only currently supports the first SDCard. Version 2 of
; the board added hardware support for a second SDCard however this is not yet
; supported in this library.
;
; Exported Functions
; SD_INIT: Initialise the SPI bus and the SDCard. MUST be called before read/write ops
; SD_WBLK:
; SD_RBLK:
;
; SDCard access is not trivial. The following references have been particularly useful
; in reverse engineering the SDCard command interface:
;
;    http://elm-chan.org/docs/mmc/mmc_e.html
;    https://www.microchip.com/forums/m530149.aspx



          extrn  SPI_BEG, SPI_END, SPI_INIT, SPI_ACMD, SPI_TXB, SPI_SEL
          extrn  SPI_RXB, SPI_CM1, SPI_CMN, SPI_BRD, SPI_BWR

          ; For debug
          ; extrn  WRITE_8, WRITE_16

          ; Operational exports
          public SD_SEL, SD_INIT, SD_RST, SD_WBLK, SD_RBLK, SD_PRES

          ; Debug symbols
          public _RSET, _SCND, _OCR, _AINIT, _SBLK, _CMDBUF
          CSEG

; ------ SD_RST
; Force SDCard re-initialisation. This would be required if the
; SDCard in one of the carriers in replaced (or card removed then
; re-inserted). Without calling SD_RST the card won't be reset and
; placed into the correct operational mode.
SD_RST:  XOR     A
         LD      (SD_STAT+1),A   ; Card 0 initialisation status
         LD      (SD_STAT+4),A   ; Card 1 initialisation status
         RET

; ------ SD_PRES
; The function takes no parameters and returns a two bit result
; in the accumulator (A):
;    Bit 0: Card 0 presense
;    Bit 1: Card 1 presense
; The value of each bit will be either:
;     0: There is an adaptor fitted but there's no card inserted
;     1: Either there's no adaptor OR there is an adaptor and there
;        is a card inserted into the adaptor.
; NOTE:
; The hardware can't distinguish between card present and adaptor
; missing due to the way the adaptor hardware works. As such it's
; recommended that slot 0 at least have an SDCard adaptor even if
; not used.
SD_PRES:  IN         A,(SPIIN)
          AND        SDC0_PR | SDC1_PR
          RRCA
          RRCA
          RRCA
          RET

; ------ SD_TST
; Test whether the currently selected SDCard is installed.
; This function returns the SPI device number for the selected
; SDCard. Card 0 returns 0, card 1 returns 1.
;
; Return:
;     Z flag SET if the card is NOT installed.
;    HL points to SD_STAT block.
;     A is the SPI device ID for the selected SDCard
SD_TST:   OR        A             ; Which drive?
          IN        A,(SPIIN)
          LD        HL,SD_STAT+2
          JR        Z,_tst1
          LD        HL,SD_STAT+5  ; Move to second SD Card control block
_tst1:    AND       (HL)          ; Mask to the correct bit in the input data for this card
          DEC       HL
          DEC       HL            ; Back to start of D control block
          LD        A,(HL)
          RET                     ; Do nothing if there's no card

; ------ SD_SEL
; Select one of the SDCards (0 or 1)
; A: the device number. Anything other than 0 or 1 will cause no device to
; be selected.
SD_SEL:   CP         2           ; Only valid devices are 0 and 2
					JR         NC,_baddev  ; Invalid device number

          ; Check whether that drive contains a card
          PUSH       HL
					CALL       SD_TST      ; Returns SPI device ID for selected card

          ; Record the requested card even if it is not present. Previously
          ; this returned without changing anything, so the following
          ; operations went to the previously selected card (a write to an
          ; absent card 1 ended up on card 0).
          LD         (CUR_DEV),A
          LD         (CUR_SD),HL
					POP        HL
          JR         NZ,_sdsel
_baddev:  LD         A,5         ; No card or invalid number: no chip select active
_sdsel:   JR        SPI_SEL      ; And do the actual SPI device activation/selection


; ------ SD_INIT
; Initialise the currently selected SDCard (set via SD_SEL)
;
; Initialises the SPI interface and then sets the correct operational
; mode for the SDCard.
;
; This function MUST be called before the read/write block operations. This
; function can be called multiple times and should be called before all
; read/write operations.
;
; The SDCard is set to have a block size of 512 bytes.
;
SD_INIT:  PUSH      HL
          PUSH      DE
          PUSH      BC
          LD        A,(CUR_DEV)     ; Currently installed device
          CALL      SD_TST
          JR        NZ,_havdev      ; If zero then card not installed.

          ; There's no device. HL points to the device control block. Clear the init flag
          ; so that next time, if the card has been inserted, it will be properly initialised.
          XOR       A
          INC       HL
          LD        (HL),A
          JR        _fin

_havdev:  CALL      SPI_SEL         ; SD_TST returns the SPI device number. Select it.

          ; Does this card need to be initialised?
          INC       HL
          LD        A,(HL)
          OR        A
          JR        Z,_doinit       ; Card needs initialisation.
          CALL      SPI_END
          JR        _fin

_doinit:  PUSH      HL              ; HL -> initialisation flag of this card
          CALL      SPI_INIT        ; Initialise the SPI interface
          CALL      SPI_END

          ; SD Card initialisation sequence. Every step now has a retry limit:
          ; previously a card that did not answer (or a socket without an
          ; adapter, which reads as "card present") hung the machine forever.
          CALL      _RSET
          JR        NZ,_ifail       ; Card never entered the idle state
          CALL      _SCND           ; CMD8: is this a v2 card (SDHC possible)?
          CALL      _OCR
          CALL      _AINIT
          JR        NZ,_ifail        ; ACMD41 did not complete (timeout or error)
          CALL      _OCR            ; Final OCR: CCS bit = block addressing

          ; Set block size to 512 bytes
          CALL      _SBLK

          ; Flag: 1 = SDSC card (byte addresses), 2 = SDHC/SDXC (block addresses)
          LD        A,(_CMDBUF+1)   ; First OCR byte (bits 31-24)
          AND       40h             ; CCS
          LD        A,1
          JR        Z,_isdsc
          INC       A
_isdsc:   POP       HL
          LD        (HL),A
          OR        A               ; NZ: initialised (as before)
          JR        _fin

_ifail:   POP       HL
          XOR       A               ; Left uninitialised: retried on the next call
          LD        (HL),A
_fin:     POP       BC
          POP       DE
          POP       HL
          RET

; _RSET: Send a card reset command (CMD0) until the card answers 01 (idle).
; Returns Z on success, NZ after 32 failed attempts.
_RSET:    LD         A,32
_rset1:   PUSH       AF
          LD         BC,9540h    ; CMD0, CRC 95
          CALL       SPI_CMN
          PUSH       AF
          CALL       SPI_END
          POP        AF
          JR         C,_rsetto   ; MISO stuck low: no point retrying
          DEC        A
          JR         Z,_rsetok
          POP        AF
          DEC        A
          JR         NZ,_rset1   ; Start again
          INC        A           ; NZ: failed
          RET
_rsetto:  POP        AF
          OR         1           ; NZ: failed
          RET
_rsetok:  POP        AF
          XOR        A           ; Z: success
          RET

; ----------- SEND_IF_COND --------
; CMD 08
; Response is stored in the _CMDBUF structure. If the card answers with the
; pattern (R1 = 01 and echo AA) it is a v2 card and ACMD41 is sent with HCS = 1.
_SCND:    LD         BC,8740h + 8
          LD         HL,0
          LD         DE,01AAh
          CALL       SPI_CM1
					CALL       _RD4

          LD         HL,0           ; Default: v1 (HCS = 0)
          LD         A,(_CMDBUF)
          DEC        A              ; equal to 1?
          JR         NZ,_scnd1      ; Nope so sticking with V1
          LD         A,(_CMDBUF+4)
          CP         0AAh
          JR         NZ,_scnd1
          LD         H,40h          ; v2: HCS = 1 (bit 30 of the argument)
_scnd1:   LD         (_HCS),HL
          LD         HL,_CMDBUF
          RET

; ------ _OCR (CMD58 - READ_OCR)
; Read 4-byte OCR into _CMDBUF+1..4 (R1 in _CMDBUF+0)
_OCR:     LD         BC,0FF40h+58
          CALL       SPI_CMN

					; Read a short SPI/SDCard response - shared with _SCND
					; Result in _CMDBUF
_RD4:     LD         DE,_CMDBUF
          LD         (DE),A
          INC        DE

          ; And the next 4 response bytes
          LD         B,2
          CALL       SPI_BRD
          JR         SPI_END

; ----------- ACMD41 --------
; Repeats CMD55 + ACMD41 until the card leaves the idle state. Previously the
; argument was always 0 (HCS = 0): an SDHC card (over 2 GB) then never leaves
; the idle state, and the loop had no limit. Now HCS is set from the CMD8
; result and the loop gives up after 255 attempts (~2 s at 7.37 MHz).
; Returns NZ if the card is not ready
;          Z if the card is ready to use.
_AINIT:   LD         A,255
_ain1:    LD         (_ATRY),A      ; Retry count
          CALL       SPI_ACMD       ; Prefix command

          ; If we didn't get success at this point then wait and retry
          LD         A,0FEh
          AND        B              ; Result from the ACMD command
          RET        NZ             ; Failed so card NOT ready. Return A=0

          LD         BC,0ff40h+41   ; Good response.
          LD         HL,(_HCS)
          LD         DE,0
          CALL       SPI_CM1

          ; Wait for zero byte
					LD         B,A            ; Save response R1 in B
          CALL       SPI_END
					LD         A,B
					OR         A              ; Sets Z if R1 == 0
          LD         A,1            ; Does NOT change Z! So RET Z returns with A=1 AND Z SET!
          RET        Z              ; If Z then card is ready an we can return.
          CALL       _PAUSE
          LD         A,(_ATRY)
          DEC        A
          JR         NZ,_ain1
					INC        A              ; NZ on timeout
          RET

; ----------- SET BLOCK SIZE --------
; CMD 16 - Set 512 BYTE BLOCK SIZE
_SBLK:    LD         BC,0FF40h+16
          LD         HL,0
          LD         DE,512      ; block size of 512 bytes
          CALL       SPI_CM1
          JR         SPI_END

; ---- _PAUSE
; Simple ~7.6 ms delay loop (at 7.37 MHz).
_PAUSE:     LD      H,$0F
.del_1:     LD      L,$FF
.del_2:     DEC     L
            JR      NZ,.del_2
            DEC     H
            JR      NZ,.del_1
            RET


; ----------- WRITE BLOCK -----------
; SDCard address is a 512byte sector number which needs to be scaled up to
; a byte address for older cards.
;
; ALL WRITES ARE 512 BYTES!!!
;
; HL  - SD address upper word...
; DE  - SD address lower word...
; BC  - Points to the buffer containing the data to write.
;
; NOTE: The correct drive must have been selected in SD_INIT BEFORE attempting
; to read or write from a drive.
;
; OUTPUT: A=0,  Z set for success
;         A!=0, Z clear for fail
SD_WBLK:  CALL       SD_INIT        ; Writes did not initialise the card: if the first
                                    ; operation after power-up was a write (e.g. WI or
                                    ; SW) the card was still idle, rejected the command
                                    ; and the error was lost. SD_INIT preserves BC, DE
                                    ; and HL and does nothing if already initialised.
          CALL       _PRSNT         ; Check whether the card is present.
          JR         NZ,.wrgo
          DEC        A              ; A = FF, NZ
          RET

					; There is a card - we can try and do the write.
.wrgo:    CALL       SCL_AD         ; Scale the address for the card type
          PUSH       BC             ; Save buffer address
          ; Send command...
          LD         BC,0FF40h + 24 ; CMD24 (WRITE_BLOCK)
          CALL       SPI_CM1

					; The sector address has now be sent so HLDE are now available.
          OR         A
					JR         NZ,.werr

          ; Wait for ready (read FF byte from SD card). Previously unbounded.
          LD         DE,8000
.loop2:   CALL       SPI_RXB        ; Doesn't need HL saved in this case.
          INC        A
          JR         Z,.wrrdy
          DEC        DE
          LD         A,D
          OR         E
          JR         NZ,.loop2
          DEC        A              ; A = FF: timed out

.werr:    POP        DE
          JR         _blkdn

.wrrdy:
					LD         A,0FEh         ; Send the start token for CMD24
          CALL       SPI_TXB

          ; Write out the block...
          LD         B,00h          ; 256x2 bytes
          POP        HL             ; Get the buffer address back but into HL where we can use it.
          CALL       SPI_BWR

          ; 2 byte CRC (NOT USED)
          CALL       SPI_RXB        ; Don't save HL
          CALL       SPI_RXB        ; Don't save HL

          ; Next inbound byte is the response code
          CALL       SPI_RXB        ; Don't save HL
          SUB        5
          JR         _blkdn

.abrt_wr: POP        BC             ; Dsicard saved buffer address
          CALL       SPI_END
          LD         A,H
          OR         A              ; NZ: error (A = R1 or FF)
          RET

; ----------- READ BLOCK -----------
; SDCard address is a 512byte sector number. For older cards this needs
; top be scaled up to a byte address. Newer cards are unchanged - they use
; 512  yte sector addresses unchanged.
; Inputs: HL  - SD address upper word...
;         DE  - SD address lower word...
;         BC  - Target buffer
; Return: A=0, Z set for success
;         A!=0, Z clear for fail
SD_RBLK:  CALL       _PRSNT             ; Presence of the SELECTED card
          JR         NZ,_rdgo           ; (previously always checked card 0)
          DEC        A                  ; No card: A = FF, NZ
          RET

_rdgo:    CALL       SCL_AD
          PUSH       BC                 ; Address of buffer to receive data
          LD         BC,0FF40h + 17     ; Command code
          CALL       SPI_CM1
          OR         A                  ; R1 not 0: the card rejected the command.
          JR         NZ,.rderr          ; Previously we waited for the token forever.

          ; Wait for the FE data token. While the card prepares the block it
          ; sends FF; a 0000xxxx byte is an error token. Limit ~0.4 s.
          LD         DE,8000            ; Limit the number of non-ready codes accepted (timeout)
.tok1:    CALL       SPI_RXB            ; Don't care about HL
					INC        A                  ; $FF means not read so retry
					JR         Z,.loop
					INC        A                  ; $FE means ready for transfer
					JR         Z,.gtok
					JR         .rderr

.loop:    DEC        DE
          LD         A,D
          OR         E
          JR         NZ,.tok1
          DEC        A                  ; A = FF: timed out

					; Anything else is an error - recreate the token returned
.rderr:   POP        DE                 ; Discard the buffer address
					JR         _blkdn

.gtok:    POP        DE                ; Where to write the data
          ; Block read 512byte block
          LD         B,0               ; Number of 16 bit words to read. Read 256x2 bytes
          CALL       SPI_BRD
          CALL       SPI_RXB           ; CRC (2 bytes, unused): reading it leaves the
          CALL       SPI_RXB           ; card ready for the next command
					XOR        A                 ; Z and A = 0: success

					; Exit shared with block write (SD_BWRT)
_blkdn:   LD         H,A
          CALL       SPI_END
					LD         A,H
					OR         A
          RET

; _PRSNT: Z if the selected card (CUR_SD) is not present.
; Preserves BC, DE and HL.
_PRSNT:   PUSH       HL
          LD         HL,(CUR_SD)
          INC        HL
          INC        HL
          IN         A,(SPIIN)
          AND        (HL)
          POP        HL
          RET

; -------------- SCALE BLOCK ADDRESS ------------
; Take a 512 byte sector address. If there's an SDHC/SDXC card installed
; then the address to use in requests is the sector address. If it's an
; older card then need to convert to a byte offset adress (mult 512).
; Inputs: HLDE - 32 bit sector number
;
SCL_AD:  PUSH  HL          ; SDHC/SDXC card (flag 2): the command takes the
         LD    HL,(CUR_SD) ; block number as is, unscaled.
         INC   HL
         LD    A,(HL)
         POP   HL
         CP    2
         RET   Z           ; It's an SDHC Card so no scaling required
         LD    H,L         ; Convert to a byte address for older cards.
         LD    L,D
         LD    D,E
         LD    E,0

         SLA   D       ; And then by 2 to get to 512 block address
         RL    L
         RL    H
         RET

          DSEG

; Maintain two SDCard status blocks. Bytes in ech block are:
;    0: the SPI device ID (0 or 1)
;    1: 0 = not initialised, 1 = SDSC (byte addresses), 2 = SDHC/SDXC (block addresses)
;    2: The presense bit for this device
CUR_SD   DW    SD_STAT   ; Points to current SD_STAT block (card 0 by default)
CUR_DEV  DB    0         ; Current SDCard (default to card zero)
SD_STAT  DB    0         ; SDCard 1 SPI device ID
         DB    0         ; Set to !0 once initialised
         DB    SDC0_PR   ; Bit mask for this card's presense (from input port 64h)
         DB    1         ; SDCard 2 SPI device ID
         DB    0         ; Set to !0 once initialised
         DB    SDC1_PR   ; Bit mask for this card's presense (from input port 64h)

; _CMDBUF - small buffer for short command responses that can be returned to the caller.
_CMDBUF:   DEFS     10      ; For short response data
_HCS:      DW       0       ; High word of the ACMD41 argument (4000h = HCS)
_ATRY:     DB       0       ; ACMD41 attempts left

.END
