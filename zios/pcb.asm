          public PROC
          public PAGE_MP,PG_MP
          public P_FLAGS

          ; Register stored
          public R_PC,R_SP,R_AF,R_AF_P
          public R_BC_P,R_DE_P,R_HL_P
          public R_BC,R_DE,R_HL,R_IX,R_IY

          ; DRVMAP (Drive Map)
          ; Each entry in this table is three bytes:
          ;   byte 0:   The physical SDCard (0 or 1)
          ;   byte 1,2  The upper 10 bits of the 32 bit SD card address.
          ;
          ;THIS SPACE NEEDS TO BE INITIALISED ON RESTART.
          public DRVMAP
          public ENDPCB

          public DMA_PAGE    ; Page the application wants us to write SDcard data to
          public DMA_ADDR    ; Offset into the page of the DMA buyffer
          public DMA_PG2     ; Next page (for buffers that cross a 16K boundary)


          public SZ_PCB


          DSEG

; ------------ PROCESS CONTROL DATA -------------
; Process specific storage. Currently there's a single instance of this data.
; To "context switch" copy this data to a process backup and re-initialise
; for a separate process. In theory any number of processes can be supported
; however there needs to be a way to switch focus between processes. It's also
; going to be sslllooooowwww because of the copy requirement.

; NOTE!!!!! This pcb.rel MUST be located at the start of a 256 byte block. It is
; CURRENTLY MAPPED TO the start of 0xC000. It should be the first item limnked
; from this address so that PROC is always accessed at 0xC000. This allows a
; number of nice optimisations when managing memory.
PROC:      EQU     $
PG_MP:                            ; Alias for PAGE_MP because linker can only deal with 6 char labels!!!!
PAGE_MP:   DEFS    4              ; Used to restore/track active pages
P_FLAGS:   DEFS    1              ; Flags to be used when starting this process (default taken from NVRAM)

; ---------- DMA_??? ----------
; Each process needs its own DMA target address for SDCard data. Make this part
; of the PCB data.
DMA_ADDR   DEFS    2              ; Offset into the page of the DMA buyffer
DMA_PAGE   DEFS    1              ; Page the application wants us to write SDcard data to
DMA_PG2    DEFS    1              ; Page that follows DMA_PAGE in the application's space


; Suspenended execution registers. NOTE - application page 0
; has the applications AF and PC.
R_PC       DEFS    2
R_SP       DEFS    2 ; Initial application stack is NOT the same as ours
R_AF       DEFS    2
R_AF_P     DEFS    2
R_BC_P     DEFS    2
R_DE_P     DEFS    2
R_HL_P     DEFS    2
R_BC       DEFS    2
R_DE       DEFS    2
R_HL       DEFS    2
R_IX       DEFS    2
R_IY       DEFS    2

; SDCard disk emulation. Treat the SD card as an array of 4MB chunks (physical disks). The mapped
; space is 10bit (1024 physical spaces) each 4MB is size allowing a theoretical maximum of 4GB.
; Each physical space can be mapped into 16 logical drives. This allows an application to 'mount'
; up to 16x4MB partitions. By default the 16 available logical drives map to physical drives 1-16.
; Drive 0 is used by the loader and so is not normally used by guest operating systems.
;
; Each entry in this table is three bytes:
;   byte 0:   The physical SDCard (0 or 1)
;   byte 1:   Flags (bitmapped)
;      bit 0: Read-only
;   byte 1,2  The upper 10 bits of the 32 bit SD card address.
;
;THIS SPACE NEEDS TO BE INITIALISED ON RESTART.
SZ_DRV::   EQU     3            ; Size of each entru in bytes
DRVMAP     DEFS    16*SZ_DRV


ENDPCB     EQU     $
SZ_PCB     EQU     ENDPCB-PROC
SZ_MAP::   EQU     ENDPCB-DRVMAP ; Amount of space required to hold the whole map.
