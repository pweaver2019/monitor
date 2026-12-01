# Monitor

This is a collection of programs written in the early 1990's to troubleshoot issues on a VAX Cluster running RDB. MONITOR would tell us that there were processes in MWAIT but not what what the MWAIT was. This resulted in FIND_MWAITS.FOR, FIND_COMPUTES.FOR and PROCESS_REPLAY.FOR.

## Building

Use the BUILD.COM to build on a V8.3 or above machine. If using a machine with an older version of VMS then check the source code for the V83 changes.

## Usage

 To use these programs use MONITOR/NODISPLAY PROCESS /RECORD=filename/BEGINNING=time/END=time/INTERVAL=int. Once you have a recording in a file then you can use the commands SET COMMAND FIND_MWAITS, then use the commands MWAIT, PROCESS_REPLAY or COMPUTES.

    $ MONITOR/NODISPLAY PROCESS /RECORD=test.dat/END="+00:10"/INTERVAL=2 ! Record 10 minutes of data
    $ ASSIGN 'F$DEFAULT() PRW_MON  ! Change the .CLD to use a different logical
    $ SET COMMAND FIND_MWAITS
    $ MWAIT TEST.DAT   ! Look for any process with the state set to COLPG, MWAIT, LEFO, HIBO, SUSP, SUSPO, FPG, or COMO
    $ MWAIT TEST.DAT /COM /PFW ! Look for any process with the states listed above or with in COM or PFW state
    $ PROCESS_REPLAY TEST.DAT pid ! Show all the records for that PID
    $ COMPUTES TEST.DAT/OUTPUT=TEST.TXT  ! Creates output that can be copied to Excel and graphed. Each field is separated by a tab
