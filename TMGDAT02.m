TMGDAT02 ;TMG/kst-Table data access/store  functions;12/17/2026
         ;;1.0;TMG-LIB;**1,17**;12/17/2026
 ;
 ;"~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--
 ;"Copyright (c) 12/17/2026  Kevin S. Toppenberg MD
 ;"
 ;"This file is part of the TMG LIBRARY, and may only be used in accordence
 ;" to license terms outlined in separate file TMGLICNS.m, which should 
 ;" always be distributed with this file.
 ;"~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--
 ;
DATACMD(TMGRESULT,TMGDFN,TMGDUZ,PARAMS,DATA,TMGDT)  ;
  ;"Purpose: Channel for reading/writing data to file 22730.5 (TMG PATIENT DISCRETE TABLE DATA)
  ;"         RPC calling this is: TMG CPRS TABLE DATA CMD
  ;"Input: TMGRESULT -- an OUT PARAMETER, passed by reference. Format: ...
  ;"       TMGDFN -- patient IEN
  ;"       TMGDUZ -- User entry in NEW PERSON file. 
  ;"       PARAMS - Command to run. Format: CMD:<data>^<data>^<data>...
  ;"       DATA -- OPTIONAL.  Used by various commands, see formatting below
  ;"                 DATA(#)=<TEXT LINE>
  ;"       TMGDT -- Optional FileMan as-of date/time for LIST and GET.
  ;"                A date without a time includes that entire day.
  ;"Result: none.         
  ;"Output: TMGRESULT: Array.  TMGRESULT(1)=1^OK,  OR -1^ERROR MESSAGE.
  ;"         TMGRESULT(#)=<RESULTS>  See details per command.
  ;"COMMANDS:
  ;"  CMD="MULTI":  <-- Means that DATA stores multiple commands, with 
  ;"                    each DATA(#)=<COMMAND STRING> being a separate command.  
  ;"                    If this mode is used, the TMGRESULT must separate replies
  ;"                    by inserting a line: "CMD="_<COMMAND STRING> before reply. 
  ;"  CMD="LIST"
  ;"    PARAMS_DATA: Each piece is a desired Section name, or "*" for all 
  ;"    RESULT: TMGRESULT(#)="1^OK" OR "-1^ErrorMessage"
  ;"            TMGRESULT(#)=0^<SECTION NAME>  
  ;"            TMGRESULT(#)=1^<KEY>^<VALUE> <-- as many as needed.      
  ;"            TMGRESULT(#)=0^<Section NAME>  
  ;"            TMGRESULT(#)= ... (repeat cycle as needed)
  ;"    Completed/amended notes are visible to all. UNSIGNED notes are visible
  ;"    only to their author (TMGDUZ). LIST shows shared values only.
  ;"
  ;"  CMD="LIST ALL SECTIONS"
  ;"    Same as LIST:*, with a header for every configured section, even when empty.
  ;"    Section headers are 0^<SECTION NAME>^<SECTION IEN>. IEN 0 is unsectioned.
  ;"
  ;"  CMD="LIST TABLE DISCRETE ENTRIES"
  ;"    PARAM DATA: not used. 
  ;"    RESULT: TMGRESULT(#)="1^OK" OR "-1^ErrorMessage"
  ;"            TMGRESULT(#)=0^<TABLE IEN>^<NOTE TABLE HEADING>
  ;"            TMGRESULT(#)=1^<DISPLAY KEY NAME>^<KEY[@SECTION]>  <-- one line per enabled DISCRETE row
  ;"            Repeat for each table that has an enabled DISCRETE row.
  ;"
  ;"  CMD="GET":
  ;"    PARAMS_DATA: Each piece is a KEY or KEY@SECTION for lookup and return of VALUE.
  ;"    An existing literal key containing @ takes precedence over a qualified match.
  ;"    RESULT: TMGRESULT(#)="1^OK" OR "-1^ErrorMessage"
  ;"            TMGRESULT(#)=0^<KEY NAME>^<SECTION NAME>  
  ;"            TMGRESULT(#)=1^<VALUE> (one line when a visible value exists)
  ;"            TMGRESULT(#)=0^<KEY NAME>^<SECTION NAME>  
  ;"            TMGRESULT(#)= ... (repeat cycle as needed)
  ;"    Completed/amended notes are visible to all. UNSIGNED notes are visible
  ;"    only to their author (TMGDUZ). LIST shows shared values only.
  ;"
  ;"  CMD="SET":
  ;"    PARAMS_DATA: Piece#1 is SOURCE: 'T.<TIU IEN>' for source document, or 'P.<NEW PERSON IEN>' 
  ;"                 Piece#2 is KEY
  ;"                 Piece#3 is VALUE  
  ;"                 New keys start without a section. A value is one text line.
  ;"    RESULT: TMGRESULT(#)="1^OK" OR "-1^ErrorMessage"
  ;"    NOTE: If SOURCE is TIUIEN, then the DT of the note is used for the effective date
  ;"          of the stored table data.  E.g. if finishing a note on Friday for a 
  ;"          patient encounter on Thursday, data is stored with Thursday's date.
  ;"          If SOURCE is not provided, then TMGDUZ is used for person and date is NOW
  ;"
  ;"  CMD="ENSURE":
  ;"    PARAMS_DATA: SOURCE^KEY[@SECTION]^VALUE
  ;"    Uses SET source and date rules. Return 1^OK if already current or filed.
  ;"
  ;"  CMD="ENSURE IN SECTION"
  ;"    PARAMS_DATA: SECTION IEN (0 for unsectioned). DATA(1)=KEY, DATA(2)=VALUE.
  ;"    File as the calling user. Return 1^OK if already current or filed.
  ;"
  ;"  CMD="RENAME KEY":
  ;"    PARAMS_DATA: Piece#1 is old KEY name 
  ;"                 Piece#2 is new KEY name
  ;"    RESULT: TMGRESULT(#)="1^OK" OR "-1^ErrorMessage"
  ;"
  ;"  CMD="RENAME SECTION":
  ;"    PARAMS_DATA: Piece#1 is KEY name 
  ;"                 Piece#2 is an existing SECTION name (empty to clear)
  ;"    RESULT: TMGRESULT(#)="1^OK" OR "-1^ErrorMessage"
  ;"
  ;"  CMD="DELETE":
  ;"    PARAMS_DATA: Piece#1 is KEY name 
  ;"    RESULT: TMGRESULT(#)="1^OK" OR "-1^ErrorMessage"
  ;"    NOTE: To preserve prior data, the key will not actually be deleted.  Instead,
  ;"          if will have its name prefixed with "@" symbol, signifying its 
  ;"          deleted status.  LIST and GET omit deleted keys.
  ;"
  ;"  CMD="DELETE PER DOCUMENT":
  ;"    PARAMS_DATA: The TIU DOCUMENT IEN.
  ;"    RESULT: TMGRESULT(#)="1^OK" OR "-1^ErrorMessage"
  ;"    Physically remove this patient's value entries sourced to that note.
  ;"    Call after successful TIU deletion. Preserve the keys and other entries.
  ;"
  ;"  CMD="TABLE LINK REPORT":  <-- returns what tables link to discrete data.  
  ;"    PARAM DATA: not used. 
  ;"    RESULT: TMGRESULT(#)="1^OK" OR "-1^ErrorMessage"
  ;"            TMGRESULT(#)=<TABLE IEN>^<TABLE NAME>^<DISPLAY KEY>^<KEY[@SECTION]>  <-- one line per linkage
  ;"
  ;"  CMD="TABLE LINK UPDATES": PARAMS_DATA is SECTION IEN; DATA(#) holds saved key names.
  ;"    The filtered report adds a fifth piece containing the current shared value.
  ;"
  ;"  CMD="SET" with empty PARAMS_DATA and a DATA list:
  ;"    DATA(1) is change count. Next are pairs of KEY[@SECTION] and VALUE.
  ;"    Remaining entries are optional key specifications to resolve against the saved changes.
  ;"    Result rows: <1-BASED POSITION IN OPTIONAL KEY LIST>^<SAVED VALUE>.
  ;"
  NEW TMGDEBUG SET TMGDEBUG=0
  NEW REF SET REF=$NAME(^TMG("TMP","TMGDATACMD"))
  IF TMGDEBUG=1 DO
  . SET TMGDFN=$GET(@REF@("TMGDFN"))
  . SET PARAMS=$GET(@REF@("PARAMS"))
  . SET TMGDT=$GET(@REF@("TMGDT"))
  . KILL DATA MERGE DATA=@REF@("DATA")
  . SET TMGDUZ=$GET(@REF@("TMGDUZ"))  
  ELSE  DO
  . KILL @REF
  . SET @REF@("TMGDFN")=$GET(TMGDFN)
  . SET @REF@("PARAMS")=$GET(PARAMS)
  . SET @REF@("TMGDT")=$GET(TMGDT)
  . MERGE @REF@("DATA")=DATA
  . SET @REF@("TMGDUZ")=$GET(TMGDUZ)
  ;  
  KILL TMGRESULT SET TMGRESULT(1)="1^OK"
  SET TMGDFN=+$GET(TMGDFN),TMGDUZ=+$GET(TMGDUZ),TMGDT=+$GET(TMGDT),PARAMS=$GET(PARAMS)
  IF $$ISIEN(TMGDFN)=0 SET TMGRESULT(1)="-1^Numeric patient ID (DFN) not provided" QUIT
  IF $DATA(^DPT(TMGDFN,0))=0 SET TMGRESULT(1)="-1^Patient not found" QUIT
  NEW TABLEDFN SET TABLEDFN=$GET(^TMG(22730.5,TMGDFN,0))
  IF TABLEDFN'="",$PIECE(TABLEDFN,"^")'=TMGDFN SET TMGRESULT(1)="-1^Table data record does not match the patient" QUIT
  IF ($$ISIEN(TMGDUZ)=0)!($DATA(^VA(200,TMGDUZ))=0) SET TMGRESULT(1)="-1^Invalid user ID" QUIT
  IF $PIECE(PARAMS,":")="MULTI" DO MULTI(.TMGRESULT,TMGDFN,TMGDUZ,.DATA,TMGDT) QUIT
  DO COMMAND(.TMGRESULT,TMGDFN,TMGDUZ,PARAMS,TMGDT,.DATA)
  QUIT
  ;
MULTI(OUT,DFN,USER,DATA,ASOFDT) ; Each child command has its own reply and status.
  NEW IDX,LINE,NUM
  SET IDX=0,NUM=1
  FOR  SET IDX=$ORDER(DATA(IDX)) QUIT:IDX'>0  DO
  . QUIT:'($DATA(DATA(IDX))#2)
  . NEW REPLY SET REPLY(1)="1^OK"
  . SET NUM=NUM+1,OUT(NUM)="CMD="_DATA(IDX)
  . DO COMMAND(.REPLY,DFN,USER,DATA(IDX),ASOFDT)
  . SET LINE=0
  . FOR  SET LINE=$ORDER(REPLY(LINE)) QUIT:LINE=""  DO
  . . SET NUM=NUM+1,OUT(NUM)=REPLY(LINE)
  IF NUM=1 SET OUT(1)="-1^MULTI requires DATA commands"
  QUIT
  ;
COMMAND(OUT,DFN,USER,REQUEST,ASOFDT,DATA) ;" Dispatch one command.
  NEW CMD,ARGS
  SET CMD=$PIECE(REQUEST,":"),ARGS=$PIECE(REQUEST,":",2,999)
  IF CMD="LIST" DO  GOTO CMDDN
  . DO LIST(.OUT,DFN,ARGS,ASOFDT)
  IF CMD="LIST ALL SECTIONS" DO  GOTO CMDDN
  . DO LIST(.OUT,DFN,"*",ASOFDT,1)
  IF CMD="GET" DO  GOTO CMDDN
  . DO GET(.OUT,DFN,USER,ARGS,ASOFDT)
  IF CMD="LIST TABLE DISCRETE ENTRIES" DO  GOTO CMDDN
  . DO LISTDISC(.OUT)
  IF CMD="TABLE LINK REPORT" DO  GOTO CMDDN
  . DO LINKRPT(.OUT)
  IF CMD="TABLE LINK UPDATES" DO  GOTO CMDDN
  . DO LINKUPD(.OUT,DFN,ARGS,.DATA)
  IF CMD="MULTI" DO  GOTO CMDDN
  . SET OUT(1)="-1^Nested MULTI is not supported"
  IF CMD'="SET",CMD'="ENSURE",CMD'="ENSURE IN SECTION",CMD'="RENAME KEY",CMD'="RENAME SECTION",CMD'="DELETE",CMD'="DELETE PER DOCUMENT" DO  QUIT
  . SET OUT(1)="-1^Unknown table data command"
  ;" Keep the FileMan writes and the lookups that govern them in one transaction.
  TSTART *:SERIAL
  IF CMD="SET" DO
  . IF ARGS="",$DATA(DATA(1)) DO SETLIST(.OUT,DFN,USER,.DATA) QUIT
  . DO SETVAL(.OUT,DFN,USER,ARGS)
  IF CMD="ENSURE" DO ENSURE(.OUT,DFN,USER,ARGS)
  IF CMD="ENSURE IN SECTION" DO ENSURESEC(.OUT,DFN,USER,ARGS,.DATA)
  IF CMD="RENAME KEY" DO RENAMEKEY(.OUT,DFN,ARGS)
  IF CMD="RENAME SECTION" DO RENAMESECT(.OUT,DFN,ARGS)
  IF CMD="DELETE" DO DELETE(.OUT,DFN,ARGS)
  IF CMD="DELETE PER DOCUMENT" DO DELDOC(.OUT,DFN,ARGS)
  IF +OUT(1)=1 TCOMMIT
  ELSE  TROLLBACK -1
CMDDN ;    
  QUIT
  ;
LISTDISC(OUT) ;" List configured note table headings and DISCRETE row links from ATBLCMD.
  NEW TABLEIEN,ITEMIEN,ITEM,HEADING,LABEL,SPEC,NUM,HEADER
  SET TABLEIEN=0,NUM=1
  FOR  SET TABLEIEN=$ORDER(^TMG(22708,"ATBLCMD","DISCRETE",TABLEIEN)) QUIT:TABLEIEN'>0  DO
  . SET HEADING=$$TBLHEAD(TABLEIEN) QUIT:HEADING=""
  . SET ITEMIEN=0,HEADER=0
  . FOR  SET ITEMIEN=$ORDER(^TMG(22708,"ATBLCMD","DISCRETE",TABLEIEN,ITEMIEN)) QUIT:ITEMIEN'>0  DO
  . . QUIT:$$DISABLED^TMGPXR02(TABLEIEN,ITEMIEN)
  . . SET ITEM=$GET(^TMG(22708,TABLEIEN,1,ITEMIEN,0))
  . . SET LABEL=$PIECE(ITEM,"^"),SPEC=$$DISCSPEC(ITEM)
  . . QUIT:LABEL=""  QUIT:SPEC=""
  . . IF 'HEADER SET NUM=NUM+1,OUT(NUM)="0^"_TABLEIEN_"^"_HEADING,HEADER=1
  . . SET NUM=NUM+1,OUT(NUM)="1^"_LABEL_"^"_SPEC
  QUIT
  ;
DISCSPEC(ITEM) ;" Return the configured key specification for a DISCRETE line item.
  NEW PARSED,SPEC,KEY,SECTION
  SET PARSED=$$PARSEPRM^TMGTIUO8($$TRIM^XLFSTR($PIECE(ITEM,"^",7)))
  IF $$UP^XLFSTR($PIECE(PARSED,"^"))'="DISCRETE" QUIT ""
  SET SPEC=$PIECE(PARSED,"^",2)
  IF '$$KEYSPEC(SPEC,.KEY,.SECTION) QUIT ""
  QUIT SPEC
  ;
SETLIST(OUT,DFN,USER,DATA) ;" File an atomic list of explicit key/value changes, then resolve requested keys.
  NEW COUNT,IDX,SPEC,VALUE,KEY,SECTION,KEYIEN,CHANGED,ROW,NUM
  SET COUNT=$GET(DATA(1)),IDX=2
  IF '$$ISIEN(COUNT) SET OUT(1)="-1^SET requires a positive change count" QUIT
  FOR ROW=1:1:COUNT DO  QUIT:+OUT(1)<0
  . IF '$DATA(DATA(IDX))!('$DATA(DATA(IDX+1))) SET OUT(1)="-1^SET requires a key and value for each change" QUIT
  . SET SPEC=DATA(IDX),VALUE=DATA(IDX+1),IDX=IDX+2
  . IF '$$KEYSPEC(SPEC,.KEY,.SECTION) SET OUT(1)="-1^Invalid linked key" QUIT
  . SET KEYIEN=$$DISCIEN(DFN,KEY,SECTION)
  . IF KEYIEN>0,$DATA(CHANGED(KEYIEN)),CHANGED(KEYIEN)'=VALUE SET OUT(1)="-1^Conflicting changes for "_KEY QUIT
  . DO SETVAL(.OUT,DFN,USER,"^"_SPEC_"^"_VALUE,1)
  . QUIT:+OUT(1)<0
  . IF KEYIEN=0 SET KEYIEN=$$DISCIEN(DFN,KEY,SECTION)
  . IF KEYIEN>0 SET CHANGED(KEYIEN)=VALUE
  IF +OUT(1)<0 QUIT
  SET NUM=1,ROW=0
  FOR  QUIT:'$DATA(DATA(IDX))  DO  SET IDX=IDX+1
  . SET ROW=ROW+1
  . QUIT:'$$KEYSPEC(DATA(IDX),.KEY,.SECTION)
  . SET KEYIEN=$$DISCIEN(DFN,KEY,SECTION)
  . IF KEYIEN>0,$DATA(CHANGED(KEYIEN)) SET NUM=NUM+1,OUT(NUM)=ROW_"^"_CHANGED(KEYIEN)
  QUIT
  ;
TBLHEAD(IEN) ;" Heading written into the note.
  NEW NODE,HEADING SET NODE=$GET(^TMG(22708,IEN,0)),HEADING=$PIECE(NODE,"^",2)
  QUIT $SELECT(HEADING'="":HEADING,1:$PIECE(NODE,"^"))
  ;
LINKUPD(OUT,DFN,SECID,DATA) ;" Resolve saved keys within the edited section before filtering table links.
  NEW CHANGED,IDX,KEY,KEYIEN
  IF SECID'=0,'$$ISIEN(SECID) SET OUT(1)="-1^Invalid table data section IEN" QUIT
  IF SECID>0,$PIECE($GET(^TMG(22730.6,SECID,0)),"^")="" SET OUT(1)="-1^Table data section not found" QUIT
  SET IDX=0
  FOR  SET IDX=$ORDER(DATA(IDX)) QUIT:IDX'>0  DO
  . SET KEY=$GET(DATA(IDX)) QUIT:'$$VALIDKEY(KEY)
  . SET KEYIEN=$$DISCIEN(DFN,KEY,"",SECID)
  . IF KEYIEN>0 SET CHANGED(KEYIEN)=$$VALUE(DFN,KEYIEN,0,0)
  IF $DATA(CHANGED) DO LINKRPT(.OUT,DFN,.CHANGED)
  QUIT
  ;
LINKRPT(OUT,DFN,CHANGED) ;" Report DISCRETE links. DFN requests only links affected by saved values.
  NEW TABLEIEN,TABLENAME,ITEMIEN,ITEM,DISPLAYKEY,SPEC,KEY,SECTION,NUM,FILTER,KEYIEN,ROW,LABELS,NAMES,NAME
  SET FILTER=($GET(DFN)>0)
  IF FILTER DO
  . SET TABLEIEN=0
  . FOR  SET TABLEIEN=$ORDER(^TMG(22708,TABLEIEN)) QUIT:'$$ISIEN(TABLEIEN)  DO
  . . SET NAME=$$UP^XLFSTR($$TRIM^XLFSTR($$TBLHEAD(TABLEIEN)))
  . . IF NAME'="" SET NAMES(NAME)=$GET(NAMES(NAME))+1
  SET TABLEIEN=0,NUM=1
  FOR  SET TABLEIEN=$ORDER(^TMG(22708,"ATBLCMD","DISCRETE",TABLEIEN)) QUIT:TABLEIEN'>0  DO
  . SET TABLENAME=$PIECE($GET(^TMG(22708,TABLEIEN,0)),"^")
  . IF FILTER SET TABLENAME=$$TBLHEAD(TABLEIEN)
  . QUIT:TABLENAME=""
  . IF FILTER,$GET(NAMES($$UP^XLFSTR($$TRIM^XLFSTR(TABLENAME))))'=1 QUIT
  . KILL LABELS
  . IF FILTER DO
  . . SET ITEMIEN=0
  . . FOR  SET ITEMIEN=$ORDER(^TMG(22708,TABLEIEN,1,ITEMIEN)) QUIT:'$$ISIEN(ITEMIEN)  DO
  . . . QUIT:$$DISABLED^TMGPXR02(TABLEIEN,ITEMIEN)
  . . . SET DISPLAYKEY=$$UP^XLFSTR($$TRIM^XLFSTR($PIECE($GET(^TMG(22708,TABLEIEN,1,ITEMIEN,0)),"^")))
  . . . IF DISPLAYKEY'="" SET LABELS(DISPLAYKEY)=$GET(LABELS(DISPLAYKEY))+1
  . SET ITEMIEN=0
  . FOR  SET ITEMIEN=$ORDER(^TMG(22708,"ATBLCMD","DISCRETE",TABLEIEN,ITEMIEN)) QUIT:ITEMIEN'>0  DO
  . . SET ITEM=$GET(^TMG(22708,TABLEIEN,1,ITEMIEN,0))
  . . SET DISPLAYKEY=$PIECE(ITEM,"^")
  . . QUIT:DISPLAYKEY=""
  . . SET SPEC=$$DISCSPEC(ITEM)
  . . QUIT:'$$KEYSPEC(SPEC,.KEY,.SECTION)
  . . SET ROW=TABLEIEN_"^"_TABLENAME_"^"_DISPLAYKEY_"^"_SPEC
  . . IF FILTER DO  QUIT:ROW=""
  . . . SET KEYIEN=$$DISCIEN(DFN,KEY,SECTION)
  . . . IF (KEYIEN'>0)!('$DATA(CHANGED(KEYIEN))) SET ROW="" QUIT
  . . . IF $$DISABLED^TMGPXR02(TABLEIEN,ITEMIEN) SET ROW="" QUIT
  . . . IF $GET(LABELS($$UP^XLFSTR($$TRIM^XLFSTR(DISPLAYKEY))))'=1 SET ROW="" QUIT
  . . . SET ROW=ROW_"^"_CHANGED(KEYIEN)
  . . SET NUM=NUM+1,OUT(NUM)=ROW
  QUIT
  ;
LIST(OUT,DFN,ARGS,ASOFDT,ALLSECS) ;" Group active keys by section. An empty name is unsectioned.
  NEW KEYIEN,KEY,SECTION,NUM,IDX,WANTED,ALL,ROWS,KEYS,SECNAME,SECIEN,HASPAT
  SET ALLSECS=+$GET(ALLSECS),HASPAT=$DATA(^TMG(22730.5,DFN,0))
  IF 'HASPAT,'ALLSECS QUIT
  IF ALLSECS DO
  . SET SECIEN=0
  . FOR  SET SECIEN=$ORDER(^TMG(22730.6,SECIEN)) QUIT:'$$ISIEN(SECIEN)  DO
  . . SET SECNAME=$PIECE($GET(^TMG(22730.6,SECIEN,0)),"^")
  . . IF SECNAME'="" SET ROWS("S"_SECNAME,SECIEN)=""
  SET ALL=(ARGS=""),NUM=1
  FOR IDX=1:1:$LENGTH(ARGS,"^") DO
  . SET SECTION=$PIECE(ARGS,"^",IDX)
  . IF SECTION="*" SET ALL=1 QUIT
  . SET WANTED("S"_SECTION)=1
  IF HASPAT,ALL!$DATA(WANTED("S")) DO
  . ;" Unsectioned keys have no AC entry.
  . SET KEYIEN=0
  . FOR  SET KEYIEN=$ORDER(^TMG(22730.5,DFN,1,KEYIEN)) QUIT:KEYIEN'>0  DO
  . . IF ALL!($$SECTION(DFN,KEYIEN)="") SET KEYS(KEYIEN)=""
  IF HASPAT,ALL=0 DO
  . SET SECTION="S"
  . FOR  SET SECTION=$ORDER(WANTED(SECTION)) QUIT:SECTION=""  DO
  . . SET SECNAME=$EXTRACT(SECTION,2,999),SECIEN=0
  . . FOR  SET SECIEN=$ORDER(^TMG(22730.6,"B",$EXTRACT(SECNAME,1,30),SECIEN)) QUIT:SECIEN'>0  DO
  . . . QUIT:$PIECE($GET(^TMG(22730.6,SECIEN,0)),"^")'=SECNAME
  . . . ;" AC uses the internal SECTION pointer value.
  . . . SET KEYIEN=0
  . . . FOR  SET KEYIEN=$ORDER(^TMG(22730.5,"AC",SECIEN,DFN,KEYIEN)) QUIT:KEYIEN'>0  SET KEYS(KEYIEN)=""
  SET KEYIEN=0
  FOR  SET KEYIEN=$ORDER(KEYS(KEYIEN)) QUIT:KEYIEN'>0  DO
  . SET KEY=$PIECE($GET(^TMG(22730.5,DFN,1,KEYIEN,0)),"^")
  . QUIT:KEY=""  QUIT:$EXTRACT(KEY)="@"
  . SET SECTION="S"_$$SECTION(DFN,KEYIEN)
  . IF 'ALL,'$DATA(WANTED(SECTION)) QUIT
  . SET SECIEN=0
  . IF ALLSECS,SECTION'="S" SET SECIEN=+$PIECE($GET(^TMG(22730.5,DFN,1,KEYIEN,0)),"^",2)
  . SET ROWS(SECTION,SECIEN,KEY,KEYIEN)=$$VALUE(DFN,KEYIEN,ASOFDT,0)
  SET SECTION=""
  FOR  SET SECTION=$ORDER(ROWS(SECTION)) QUIT:SECTION=""  DO
  . SET SECIEN=""
  . FOR  SET SECIEN=$ORDER(ROWS(SECTION,SECIEN)) QUIT:SECIEN=""  DO
  . . SET NUM=NUM+1,OUT(NUM)="0^"_$EXTRACT(SECTION,2,999),KEY=""
  . . IF ALLSECS SET OUT(NUM)=OUT(NUM)_"^"_SECIEN
  . . FOR  SET KEY=$ORDER(ROWS(SECTION,SECIEN,KEY)) QUIT:KEY=""  DO
  . . . SET KEYIEN=0
  . . . FOR  SET KEYIEN=$ORDER(ROWS(SECTION,SECIEN,KEY,KEYIEN)) QUIT:KEYIEN=""  DO
  . . . . SET NUM=NUM+1,OUT(NUM)="1^"_KEY_"^"_ROWS(SECTION,SECIEN,KEY,KEYIEN)
  QUIT
  ;
GET(OUT,DFN,USER,ARGS,ASOFDT) ;" Include the caller's own UNSIGNED notes.
  NEW IDX,KEY,SPEC,SECNAME,KEYIEN,NUM,VALUE
  IF ARGS="" SET OUT(1)="-1^GET requires a key name" QUIT
  SET NUM=1
  FOR IDX=1:1:$LENGTH(ARGS,"^") DO  QUIT:+OUT(1)<0
  . SET SPEC=$PIECE(ARGS,"^",IDX),KEY=SPEC,SECNAME="",KEYIEN=0
  . IF '$$VALIDKEY(SPEC) SET OUT(1)="-1^Invalid key name" QUIT
  . IF SPEC["@" DO
  . . SET KEYIEN=$$DISCMATCH(DFN,SPEC,"")
  . . IF KEYIEN=0,'$$KEYSPEC(SPEC,.KEY,.SECNAME) SET KEY=SPEC,SECNAME=""
  . IF '$$VALIDKEY(KEY) SET OUT(1)="-1^Invalid key name" QUIT
  . IF KEYIEN=0 SET KEYIEN=$$DISCIEN(DFN,KEY,SECNAME)
  . IF KEYIEN<0 SET OUT(1)="-1^Duplicate key: "_KEY QUIT
  . SET NUM=NUM+1,OUT(NUM)="0^"_KEY_"^"_$$SECTION(DFN,KEYIEN)
  . IF KEYIEN=0 QUIT
  . SET VALUE=$$VALUE(DFN,KEYIEN,ASOFDT,USER)
  . IF VALUE'="" SET NUM=NUM+1,OUT(NUM)="1^"_VALUE
  IF +OUT(1)<0 FOR IDX=2:1:NUM KILL OUT(IDX)
  QUIT
  ;
ENSURE(OUT,DFN,USER,ARGS) ; File only when the shared or staged value needs to change.
  DO SETVAL(.OUT,DFN,USER,ARGS,1)
  QUIT
  ;
ENSURESEC(OUT,DFN,USER,SECID,DATA) ;" File one key/value pair in the exact section from LIST ALL SECTIONS.
  IF SECID'=0,'$$ISIEN(SECID) SET OUT(1)="-1^Invalid table data section IEN" QUIT
  IF SECID>0,$PIECE($GET(^TMG(22730.6,SECID,0)),"^")="" SET OUT(1)="-1^Table data section not found" QUIT
  DO SETVAL(.OUT,DFN,USER,"^"_$GET(DATA(1))_"^"_$GET(DATA(2)),1,0,SECID)
  QUIT
  ;
SETVAL(OUT,DFN,USER,ARGS,ENSURE,LITERAL,SECID) ; Add a value, updating the same pending note/key on repeat saves.
  ;" LITERAL bypasses aliases for the initial import, which files specific stored names.
  NEW KEY,SECNAME,SEC,VALUE,SOURCE,DATE,NOTE,PENDING,KEYIEN,ENTRY,ROW,ISSAME,PATIENT
  NEW PATIENS,KEYIENS,IENS,FDA,NEWIENS,ERR
  IF $LENGTH(ARGS,"^")'=3 SET OUT(1)="-1^Expected SOURCE, KEY and VALUE" QUIT
  SET PATIENT=$PIECE($GET(^TMG(22730.5,DFN,0)),"^")
  IF PATIENT'="",PATIENT'=DFN SET OUT(1)="-1^Table data record does not match the patient" QUIT
  SET KEY=$PIECE(ARGS,"^",2),SECNAME="",VALUE=$PIECE(ARGS,"^",3),ENSURE=+$GET(ENSURE)
  SET SECID=$GET(SECID)
  IF ENSURE,SECID="",'$$KEYSPEC(KEY,.KEY,.SECNAME) SET OUT(1)="-1^Expected KEY or KEY@SECTION" QUIT
  IF ($LENGTH(KEY)<3)!($LENGTH(KEY)>80)!('$$VALIDKEY(KEY)) DO  QUIT
  . SET OUT(1)="-1^Key must be 3 to 80 characters and cannot begin with @"
  IF VALUE=""!(VALUE="@")!($LENGTH(VALUE)>160)!(VALUE?.E1C.E) DO  QUIT
  . SET OUT(1)="-1^Value must be 1 to 160 characters of text and cannot be @"
  DO SOURCE(.OUT,DFN,USER,$PIECE(ARGS,"^"),.SOURCE,.DATE,.NOTE,.PENDING)
  IF +OUT(1)<0 QUIT
  SET KEYIEN=$SELECT($GET(LITERAL):$$DISCMATCH(DFN,KEY,SECNAME,SECID),1:$$DISCIEN(DFN,KEY,SECNAME,SECID))
  SET SEC=+SECID,ISSAME=0
  IF KEYIEN<0 SET OUT(1)="-1^Duplicate key: "_KEY QUIT
  IF ENSURE,KEYIEN SET ISSAME=($$VALUE(DFN,KEYIEN,0,0)=VALUE)
  IF NOTE,KEYIEN DO  QUIT:ENTRY
  . SET ENTRY=""
  . FOR  SET ENTRY=$ORDER(^TMG(22730.5,DFN,1,KEYIEN,1,ENTRY),-1) QUIT:ENTRY=""  DO  QUIT:$PIECE(ROW,"^",3)=SOURCE
  . . SET ROW=$GET(^TMG(22730.5,DFN,1,KEYIEN,1,ENTRY,0))
  . IF ENTRY="" QUIT
  . IF $PIECE(ROW,"^")=DATE,$PIECE(ROW,"^",2)=VALUE QUIT
  . IF ISSAME,'PENDING QUIT
  . IF 'PENDING,'ENSURE SET ENTRY="" QUIT
  . SET IENS=ENTRY_","_KEYIEN_","_DFN_","
  . SET FDA(22730.511,IENS,.01)=DATE,FDA(22730.511,IENS,.02)=VALUE
  . DO FILE^DIE("","FDA","ERR")
  . DO FMERROR(.OUT,.ERR)
  IF ISSAME QUIT
  IF KEYIEN=0,SECNAME'="" DO  QUIT:+OUT(1)<0
  . SET SEC=$$SECIEN(SECNAME)
  . IF SEC=0 SET OUT(1)="-1^Section not found: "_SECNAME
  . IF SEC<0 SET OUT(1)="-1^Duplicate section: "_SECNAME
  SET PATIENS=DFN_","
  IF $DATA(^TMG(22730.5,DFN,0))=0 DO
  . ;" Assign the PATIENT file IEN as the table data record IEN.
  . SET PATIENS="+1,",NEWIENS(1)=DFN,FDA(22730.5,PATIENS,.01)=DFN
  SET KEYIENS=$SELECT(KEYIEN:KEYIEN,1:"+2")_","_PATIENS
  IF 'KEYIEN DO
  . SET FDA(22730.51,KEYIENS,.01)=$$UP^XLFSTR(KEY)
  . IF SEC>0 SET FDA(22730.51,KEYIENS,.02)=SEC
  SET IENS="+3,"_KEYIENS
  SET FDA(22730.511,IENS,.01)=DATE,FDA(22730.511,IENS,.02)=VALUE,FDA(22730.511,IENS,.03)=SOURCE
  DO UPDATE^DIE("","FDA","NEWIENS","ERR")
  DO FMERROR(.OUT,.ERR)
  QUIT
  ;
RENAMEKEY(OUT,DFN,ARGS) ;" Change the key label in place, preserving its value history.
  NEW KEYIEN,NEWKEY,MATCH,FDA,ERR
  IF $LENGTH(ARGS,"^")'=2 SET OUT(1)="-1^RENAME KEY requires an old and new key name" QUIT
  SET NEWKEY=$PIECE(ARGS,"^",2)
  IF '$$VALIDKEY(NEWKEY) SET OUT(1)="-1^Invalid new key name" QUIT
  SET KEYIEN=$$FINDKEY(.OUT,DFN,$PIECE(ARGS,"^"))
  IF 'KEYIEN QUIT
  SET MATCH=$$KEYIEN(DFN,NEWKEY)
  IF MATCH=KEYIEN QUIT
  IF MATCH'=0 SET OUT(1)="-1^Key already exists: "_NEWKEY QUIT
  SET FDA(22730.51,KEYIEN_","_DFN_",",.01)=NEWKEY
  DO FILE^DIE("","FDA","ERR")
  DO FMERROR(.OUT,.ERR)
  QUIT
  ;
RENAMESECT(OUT,DFN,ARGS) ;" Move one key to an existing section. Blank clears its section.
  NEW KEYIEN,NAME,SEC,FDA,ERR
  IF $LENGTH(ARGS,"^")'=2 SET OUT(1)="-1^RENAME SECTION requires a key and section name" QUIT
  SET KEYIEN=$$FINDKEY(.OUT,DFN,$PIECE(ARGS,"^"))
  IF 'KEYIEN QUIT
  SET NAME=$PIECE(ARGS,"^",2),SEC="@"
  IF NAME'="" DO  QUIT:+OUT(1)<0
  . SET SEC=$$SECIEN(NAME)
  . IF SEC<0 SET OUT(1)="-1^Duplicate section: "_NAME
  . IF SEC=0 SET OUT(1)="-1^Section not found: "_NAME
  SET FDA(22730.51,KEYIEN_","_DFN_",",.02)=SEC
  DO FILE^DIE("","FDA","ERR")
  DO FMERROR(.OUT,.ERR)
  QUIT
  ;
DELETE(OUT,DFN,KEY) ; Rename to an unused @ name. A repeated delete is harmless.
  NEW KEYIEN,PREFIX,NAME,SEQ,FDA,ERR
  IF '$$VALIDKEY(KEY) SET OUT(1)="-1^Invalid key name" QUIT
  SET KEYIEN=$$KEYIEN(DFN,KEY)
  IF KEYIEN<0 SET OUT(1)="-1^Duplicate key: "_KEY QUIT
  IF 'KEYIEN QUIT
  SET NAME="@"_$EXTRACT(KEY,1,79)
  IF $$KEYIEN(DFN,NAME) FOR SEQ=2:1 DO  QUIT:'$$KEYIEN(DFN,NAME)
  . SET PREFIX="@"_SEQ_" ",NAME=PREFIX_$EXTRACT(KEY,1,80-$LENGTH(PREFIX))
  SET FDA(22730.51,KEYIEN_","_DFN_",",.01)=NAME
  DO FILE^DIE("","FDA","ERR")
  DO FMERROR(.OUT,.ERR)
  QUIT
  ;
DELDOC(OUT,DFN,NOTE) ;" Physically delete only values sourced to this document.
  NEW KEYIEN,ENTRY,SOURCE,ADKEY,ROW,FDA,ERR
  IF '$$ISIEN(NOTE) SET OUT(1)="-1^DELETE PER DOCUMENT requires a TIU document IEN" QUIT
  ;" AD uses the first 30 characters of the internal SOURCE variable pointer.
  SET SOURCE=NOTE_";TIU(8925,",ADKEY=$EXTRACT(SOURCE,1,30),KEYIEN=0
  FOR  SET KEYIEN=$ORDER(^TMG(22730.5,"AD",ADKEY,DFN,KEYIEN)) QUIT:KEYIEN'>0  DO
  . SET ENTRY=0
  . FOR  SET ENTRY=$ORDER(^TMG(22730.5,"AD",ADKEY,DFN,KEYIEN,ENTRY)) QUIT:ENTRY'>0  DO
  . . SET ROW=$GET(^TMG(22730.5,DFN,1,KEYIEN,1,ENTRY,0))
  . . IF $PIECE(ROW,"^",3)=SOURCE SET FDA(22730.511,ENTRY_","_KEYIEN_","_DFN_",",.01)="@"
  IF $DATA(FDA) DO FILE^DIE("","FDA","ERR")
  DO FMERROR(.OUT,.ERR)
  QUIT
  ;
KEYIEN(DFN,KEY,SECNAME,SECID) ;" Match the full key and optional section through the B index.
  ;"Result: 0 if absent, key IEN if unique, -1 if ambiguous.
  NEW BKEY,IEN,MATCH
  IF KEY="" QUIT 0
  SET BKEY=$EXTRACT(KEY,1,30),IEN=0,MATCH=0,SECNAME=$GET(SECNAME),SECID=$GET(SECID)
  FOR  SET IEN=$ORDER(^TMG(22730.5,DFN,1,"B",BKEY,IEN)) QUIT:'$$ISIEN(IEN)  DO  QUIT:MATCH<0
  . QUIT:$PIECE($GET(^TMG(22730.5,DFN,1,IEN,0)),"^")'=KEY
  . QUIT:'$$MATCHSEC(DFN,IEN,SECNAME,SECID)
  . SET MATCH=$SELECT(MATCH:-1,1:IEN)
  QUIT MATCH
  ;
KEYSPEC(SPEC,KEY,SECNAME) ;" Parse KEY or KEY@SECTION.
  NEW PIECES
  SET KEY=SPEC,SECNAME="",PIECES=$LENGTH(SPEC,"@")
  IF PIECES>1 DO
  . SET SECNAME=$$TRIM^XLFSTR($PIECE(SPEC,"@",PIECES))
  . SET KEY=$$TRIM^XLFSTR($PIECE(SPEC,"@",1,PIECES-1))
  QUIT (KEY'="")&((PIECES=1)!(SECNAME'=""))
  ;
DISCIEN(DFN,KEY,SECNAME,SECID) ;" Resolve a key by name first, then by taxonomy and suffix alternatives.
  ;" Return 0 if absent, one key IEN if unique, or -1 if ambiguous.
  NEW ALIASES,NAME,IEN,MATCH
  SET SECNAME=$GET(SECNAME),SECID=$GET(SECID),MATCH=$$DISCMATCH(DFN,KEY,SECNAME,SECID)
  IF MATCH'=0 QUIT MATCH
  IF '$DATA(^TMG(22730.5,DFN,1,"B")) QUIT 0
  DO KEYALIAS(KEY,.ALIASES)
  SET NAME=""
  FOR  SET NAME=$ORDER(ALIASES(NAME)) QUIT:NAME=""  DO  QUIT:MATCH<0
  . SET IEN=$$DISCMATCH(DFN,NAME,SECNAME,SECID)
  . QUIT:IEN=0
  . IF IEN<0!(MATCH>0) SET MATCH=-1 QUIT
  . SET MATCH=IEN
  QUIT MATCH
  ;
KEYALIAS(KEY,ALIASES) ;" Return alternative names as ALIASES(upper-case name)="". Pass by reference.
  NEW KEYNAME,TAXIEN,ALIASIEN,NAME,NAMES,LEN
  KILL ALIASES
  SET KEYNAME=$$UP^XLFSTR(KEY),TAXIEN=0
  IF KEYNAME="" QUIT
  FOR  SET TAXIEN=$ORDER(^TMG(22730.7,TAXIEN)) QUIT:'$$ISIEN(TAXIEN)  DO
  . KILL NAMES
  . SET NAME=$$UP^XLFSTR($PIECE($GET(^TMG(22730.7,TAXIEN,0)),"^"))
  . QUIT:(NAME="")!('$$VALIDKEY(NAME))
  . SET NAMES(NAME)="",ALIASIEN=0
  . FOR  SET ALIASIEN=$ORDER(^TMG(22730.7,TAXIEN,1,ALIASIEN)) QUIT:'$$ISIEN(ALIASIEN)  DO
  . . SET NAME=$$UP^XLFSTR($PIECE($GET(^TMG(22730.7,TAXIEN,1,ALIASIEN,0)),"^"))
  . . IF NAME'="",$$VALIDKEY(NAME) SET NAMES(NAME)=""
  . IF $DATA(NAMES(KEYNAME)) MERGE ALIASES=NAMES
  SET LEN=$LENGTH(KEYNAME)
  IF LEN>4,LEN<79,$EXTRACT(KEYNAME,LEN-3,LEN)="LOGY" DO
  . SET ALIASES($EXTRACT(KEYNAME,1,LEN-4)_"LOGIST")=""
  IF LEN>6,$EXTRACT(KEYNAME,LEN-5,LEN)="LOGIST" DO
  . SET ALIASES($EXTRACT(KEYNAME,1,LEN-6)_"LOGY")=""
  KILL ALIASES(KEYNAME)
  QUIT
  ;
DISCMATCH(DFN,KEY,SECNAME,SECID) ;" Match one spelling, including older mixed-case names.
  NEW UPPER,IEN,MATCH,BKEY,NAME
  IF KEY="" QUIT 0
  SET SECNAME=$GET(SECNAME),SECID=$GET(SECID)
  SET UPPER=$$UP^XLFSTR(KEY),MATCH=$$KEYIEN(DFN,UPPER,SECNAME,SECID)
  IF MATCH'=0 QUIT MATCH
  SET BKEY=""
  FOR  SET BKEY=$ORDER(^TMG(22730.5,DFN,1,"B",BKEY)) QUIT:BKEY=""  DO  QUIT:MATCH<0
  . QUIT:$$UP^XLFSTR(BKEY)'=$EXTRACT(UPPER,1,30)
  . SET IEN=0
  . FOR  SET IEN=$ORDER(^TMG(22730.5,DFN,1,"B",BKEY,IEN)) QUIT:IEN'>0  DO  QUIT:MATCH<0
  . . SET NAME=$PIECE($GET(^TMG(22730.5,DFN,1,IEN,0)),"^")
  . . QUIT:$$UP^XLFSTR(NAME)'=UPPER
  . . QUIT:'$$MATCHSEC(DFN,IEN,SECNAME,SECID)
  . . SET MATCH=$SELECT(MATCH:-1,1:IEN)
  QUIT MATCH
  ;
SECIEN(NAME) ;" Resolve an exact section name through its B index.
  NEW IEN,MATCH
  SET IEN=0,MATCH=0
  FOR  SET IEN=$ORDER(^TMG(22730.6,"B",$EXTRACT(NAME,1,30),IEN)) QUIT:IEN'>0  DO  QUIT:MATCH<0
  . IF $PIECE($GET(^TMG(22730.6,IEN,0)),"^")=NAME SET MATCH=$SELECT(MATCH:-1,1:IEN)
  QUIT MATCH
  ;
FINDKEY(OUT,DFN,KEY) ;" Resolve an existing active key for a metadata edit.
  NEW KEYIEN
  IF '$$VALIDKEY(KEY) SET OUT(1)="-1^Invalid key name" QUIT 0
  SET KEYIEN=$$DISCMATCH(DFN,KEY,"")
  IF KEYIEN<0 SET OUT(1)="-1^Duplicate key: "_KEY QUIT 0
  IF KEYIEN=0 SET OUT(1)="-1^Key not found: "_KEY
  QUIT KEYIEN
  ;
SECTION(DFN,KEYIEN) ;" External name of the key's current section.
  NEW SEC
  IF 'KEYIEN QUIT ""
  SET SEC=+$PIECE($GET(^TMG(22730.5,DFN,1,KEYIEN,0)),"^",2)
  QUIT $PIECE($GET(^TMG(22730.6,SEC,0)),"^")
  ;
MATCHSEC(DFN,KEYIEN,SECNAME,SECID) ;" A supplied section IEN takes precedence over the name.
  IF SECID="",SECNAME="" QUIT 1
  IF SECID="" QUIT $$SECTION(DFN,KEYIEN)=SECNAME
  IF SECID=0 QUIT $$SECTION(DFN,KEYIEN)=""
  QUIT +$PIECE($GET(^TMG(22730.5,DFN,1,KEYIEN,0)),"^",2)=SECID
  ;
VALUE(DFN,KEYIEN,ASOFDT,USER) ;" Latest eligible effective date, then highest entry IEN.
  NEW REF,DATE,ENTRY,ROW,FOUND,RESULT
  SET REF=$NAME(^TMG(22730.5,DFN,1,KEYIEN,1,"B")),DATE="",FOUND=0,RESULT=""
  IF ASOFDT DO
  . ;" Start just above the cutoff. An integer date includes the whole day.
  . IF ASOFDT\1=ASOFDT SET DATE=ASOFDT+1 QUIT
  . SET DATE=$ORDER(@REF@(ASOFDT))
  FOR  SET DATE=$ORDER(@REF@(DATE),-1) QUIT:DATE=""  DO  QUIT:FOUND
  . QUIT:DATE'>0
  . SET ENTRY=""
  . FOR  SET ENTRY=$ORDER(@REF@(DATE,ENTRY),-1) QUIT:ENTRY=""  DO  QUIT:FOUND
  . . QUIT:'$$ISIEN(ENTRY)
  . . SET ROW=$GET(^TMG(22730.5,DFN,1,KEYIEN,1,ENTRY,0))
  . . QUIT:+$PIECE(ROW,"^")'=DATE
  . . QUIT:'$$VISIBLE(DFN,$PIECE(ROW,"^",3),USER)
  . . SET FOUND=1,RESULT=$PIECE(ROW,"^",2)
  QUIT RESULT
  ;
VISIBLE(DFN,SOURCE,USER) ;" Check linked TIU status at read time.
  NEW IEN,ROOT,NODE,STATUS
  SET IEN=$PIECE(SOURCE,";"),ROOT=$PIECE(SOURCE,";",2)
  IF '$$ISIEN(IEN) QUIT 0
  IF ROOT="VA(200," QUIT 1
  IF ROOT'="TIU(8925," QUIT 0
  SET NODE=$GET(^TIU(8925,IEN,0))
  IF +$PIECE(NODE,"^",2)'=DFN QUIT 0
  SET STATUS=$$STATUS(NODE)
  IF STATUS="COMPLETED"!(STATUS="AMENDED") QUIT 1
  IF STATUS="UNSIGNED",USER>0,+$PIECE($GET(^TIU(8925,IEN,12)),"^",2)=USER QUIT 1
  QUIT 0
  ;
SOURCE(OUT,DFN,USER,SPEC,VPTR,DATE,NOTE,PENDING) ;" Convert RPC source to internal FileMan form.
  NEW KIND,IEN,NODE,STATUS
  SET NOTE=0,PENDING=0
  IF SPEC="" SET SPEC="P."_USER
  SET KIND=$PIECE(SPEC,"."),IEN=$PIECE(SPEC,".",2)
  IF $LENGTH(SPEC,".")'=2!('$$ISIEN(IEN)) DO  QUIT
  . SET OUT(1)="-1^SOURCE must be T.<TIU IEN> or P.<NEW PERSON IEN>"
  IF KIND="P" DO  QUIT
  . IF '$DATA(^VA(200,IEN,0)) SET OUT(1)="-1^Source user not found" QUIT
  . SET VPTR=IEN_";VA(200,",DATE=$$NOW^XLFDT()
  IF KIND'="T" SET OUT(1)="-1^Unknown source type" QUIT
  SET NODE=$GET(^TIU(8925,IEN,0))
  IF +$PIECE(NODE,"^",2)'=DFN SET OUT(1)="-1^Source note not found for this patient" QUIT
  SET STATUS=$$STATUS(NODE)
  IF STATUS=""!(STATUS="DELETED")!(STATUS="RETRACTED")!(STATUS="PURGED") DO  QUIT
  . SET OUT(1)="-1^Source note has an ineligible status"
  SET DATE=+$PIECE($GET(^TIU(8925,IEN,13)),"^")
  IF DATE'>0 SET OUT(1)="-1^Source note has no reference date" QUIT
  SET NOTE=IEN,VPTR=IEN_";TIU(8925,",PENDING=(STATUS'="COMPLETED"&(STATUS'="AMENDED"))
  QUIT
  ;
STATUS(NODE) ;" TIU status name.
  QUIT $PIECE($GET(^TIU(8925.6,+$PIECE(NODE,"^",5),0)),"^")
  ;
VALIDKEY(KEY) ;
  QUIT ($EXTRACT(KEY)'="@")&(KEY'["^")&(KEY'?.E1C.E)
  ;
ISIEN(IEN) ;
  QUIT (IEN?1.N)&(IEN=+IEN)&(IEN>0)
  ;
FMERROR(OUT,ERR) ;
  IF $DATA(ERR("DIERR")) SET OUT(1)="-1^"_$$GETERRST^TMGDEBU2(.ERR)
  QUIT
  ;
COLLECT(DFN,TABLEIEN,POSITION,TEXT,PUSH) ;" Keep the last discrete value for each target in note order.
  NEW DEFS,ITEM,LABEL,SPEC,KEY,SECNAME,KEYIEN,MAP,LINE,IDX,SEP,VALUE
  DO GETDEFS^TMGTIUO8(TABLEIEN,.DEFS)
  SET ITEM=0
  FOR  SET ITEM=$ORDER(DEFS(ITEM)) QUIT:ITEM'>0  DO
  . QUIT:$$DISABLED^TMGPXR02(TABLEIEN,ITEM)
  . QUIT:$$UP^XLFSTR($PIECE(DEFS(ITEM),"^"))'="DISCRETE"
  . SET LABEL=$$UP^XLFSTR($$TRIM^XLFSTR($GET(DEFS(ITEM,.01))))
  . QUIT:LABEL=""
  . SET SPEC=$PIECE(DEFS(ITEM),"^",2)
  . IF $DATA(MAP(LABEL)),MAP(LABEL)'=SPEC SET MAP(LABEL)="" QUIT
  . SET MAP(LABEL)=SPEC
  IF '$DATA(MAP) QUIT
  SET IDX=0
  FOR  SET IDX=$ORDER(TEXT(IDX)) QUIT:IDX'>0  DO
  . SET LINE=$GET(TEXT(IDX)),SEP=$FIND(LINE," -> ")
  . QUIT:SEP=0
  . SET LABEL=$$UP^XLFSTR($$TRIM^XLFSTR($EXTRACT(LINE,1,SEP-5)))
  . SET SPEC=$GET(MAP(LABEL)) QUIT:SPEC=""
  . SET VALUE=$$TRIM^XLFSTR($EXTRACT(LINE,SEP,$LENGTH(LINE)))
  . QUIT:VALUE=""  QUIT:VALUE=$$WARNTEXT^TMGTIUOT()
  . QUIT:'$$KEYSPEC(SPEC,.KEY,.SECNAME)
  . SET KEYIEN=$$DISCIEN(DFN,KEY,SECNAME)
  . IF KEYIEN>0 DO
  . . SET KEY=$PIECE($GET(^TMG(22730.5,DFN,1,KEYIEN,0)),"^")
  . . SET SECNAME=$$SECTION(DFN,KEYIEN)
  . SET KEY=$$UP^XLFSTR(KEY),SECNAME="S"_SECNAME
  . QUIT:+$GET(PUSH(KEY,SECNAME))>POSITION
  . SET PUSH(KEY,SECNAME)=POSITION
  . SET PUSH(KEY,SECNAME,"SPEC")=SPEC,PUSH(KEY,SECNAME,"VALUE")=VALUE
  QUIT
  ;
PUSHNOTE(DFN,NOTE,PUSH,ERRORS) ;" Ensure the values selected from one signed TIU document.
  NEW KEY,SECNAME,OUT,ARGS,NUM,VALUE,SPEC,KEYIEN,ADKEY,COMPLETED
  SET KEY="",NUM=0,ADKEY=$EXTRACT(NOTE_";TIU(8925,",1,30)
  SET COMPLETED=($$STATUS($GET(^TIU(8925,NOTE,0)))="COMPLETED")
  FOR  SET KEY=$ORDER(PUSH(KEY)) QUIT:KEY=""  DO
  . SET SECNAME=""
  . FOR  SET SECNAME=$ORDER(PUSH(KEY,SECNAME)) QUIT:SECNAME=""  DO
  . . ;" An entry already sourced to this completed note takes precedence over copied table text.
  . . IF COMPLETED DO  QUIT:KEYIEN>0
  . . . SET KEYIEN=$$DISCIEN(DFN,KEY,$EXTRACT(SECNAME,2,999))
  . . . IF KEYIEN>0,'$DATA(^TMG(22730.5,"AD",ADKEY,DFN,KEYIEN)) SET KEYIEN=0
  . . SET SPEC=PUSH(KEY,SECNAME,"SPEC"),VALUE=PUSH(KEY,SECNAME,"VALUE")
  . . KILL OUT SET OUT(1)="1^OK"
  . . SET ARGS="T."_NOTE_"^"_SPEC_"^"_VALUE
  . . DO COMMAND(.OUT,DFN,0,"ENSURE:"_ARGS,0)
  . . IF +OUT(1)<0 SET NUM=NUM+1,ERRORS(NUM)=SPEC_": "_$PIECE(OUT(1),"^",2,999)
  QUIT
  ;
  ;"========== import functions.  Could delete after import done. ====
SCAN1 ;" Report table line items with a named source table in {PRIOR:table|row}.
  NEW TABLEIEN,ITEMIEN,NODE,DISPLAY,SHOWN,PARSED,PARAM
  SET TABLEIEN=0
  FOR  SET TABLEIEN=$ORDER(^TMG(22708,TABLEIEN)) QUIT:TABLEIEN'>0  DO
  . SET ITEMIEN=0,SHOWN=0
  . FOR  SET ITEMIEN=$ORDER(^TMG(22708,TABLEIEN,1,ITEMIEN)) QUIT:ITEMIEN'>0  DO
  . . SET NODE=$GET(^TMG(22708,TABLEIEN,1,ITEMIEN,0)),DISPLAY=$PIECE(NODE,"^",7)
  . . SET PARSED=$$PARSEPRM^TMGTIUO8($$TRIM^XLFSTR(DISPLAY))
  . . QUIT:$PIECE(PARSED,"^")'="PRIOR"
  . . SET PARAM=$PIECE(PARSED,"^",2)
  . . QUIT:PARAM'["|"  QUIT:$$TRIM^XLFSTR($PIECE(PARAM,"|"))=""
  . . IF SHOWN=0 WRITE !,$PIECE($GET(^TMG(22708,TABLEIEN,0)),"^") SET SHOWN=1
  . . WRITE !,"  ",$PIECE(NODE,"^"),"  ",DISPLAY
  QUIT
  ;
SCAN2 ;" Import Provider Team and Echocardiogram values for all patients.
  NEW DFN,MAXDFN,STARTTIME,LASTUPDATE,DONE,COUNTS
  IF '$$ISIEN(+$GET(DUZ)) WRITE !,"Set DUZ to the importing user before running SCAN2.",! QUIT
  IF '$DATA(^VA(200,DUZ,0)) WRITE !,"The importing user was not found.",! QUIT
  IF '$DATA(^TMG(22730.6,"B","PROVIDER_TEAM")) WRITE !,"Missing PROVIDER_TEAM section.",! QUIT
  IF '$DATA(^TMG(22730.6,"B","STUDIES/PROCEDURES")) WRITE !,"Missing STUDIES/PROCEDURES section.",! QUIT
  SET MAXDFN=+$ORDER(^DPT("@"),-1)
  IF MAXDFN'>0 WRITE !,"No patients to scan.",! QUIT
  SET STARTTIME=$HOROLOG,LASTUPDATE=STARTTIME,(DFN,DONE)=0
  DO PROGBAR^TMGUSRI2(0,"Importing prior table data",0,MAXDFN,80,STARTTIME)
  FOR  SET DFN=$ORDER(^DPT(DFN)) QUIT:DFN'>0  DO
  . QUIT:'$DATA(^DPT(DFN,0))
  . IF LASTUPDATE'=$HOROLOG DO
  . . DO PROGBAR^TMGUSRI2(DONE,"Importing prior table data",0,MAXDFN,80,STARTTIME)
  . . SET LASTUPDATE=$HOROLOG
  . DO SCAN2TAB(DFN,"PROVIDER TEAM","PROVIDER_TEAM","",.COUNTS)
  . DO SCAN2TAB(DFN,"STUDIES","STUDIES/PROCEDURES","ECHOCARDIOGRAM",.COUNTS)
  . SET DONE=DFN
  DO PROGBAR^TMGUSRI2(MAXDFN,"Import complete",0,MAXDFN,80,STARTTIME)
  WRITE !,"Values added: ",+$GET(COUNTS("ADDED")),!
  WRITE "Values already present: ",+$GET(COUNTS("EXISTS")),!
  WRITE "Errors: ",+$GET(COUNTS("ERROR")),!
  QUIT
  ;
SCAN2TAB(DFN,TABLE,SECTION,ONLYKEY,COUNTS) ;" Read the renderer's array and file matching values.
  NEW ARRAY,OPTION,DROP,KEY,VALUE,OUT
  SET OPTION("HTML")=0,OPTION("ALL NOTES")=0
  SET DROP=$$GETTABLX^TMGTIUOJ(DFN,TABLE,.ARRAY,.OPTION)
  ;" Use the structured pairs. Numbered free-text and !MISC! lines are ignored.
  SET KEY=""
  FOR  SET KEY=$ORDER(ARRAY("KEY-VALUE",KEY)) QUIT:KEY=""  DO
  . QUIT:$$UP^XLFSTR(KEY)="SOURCE-DATE"
  . IF ONLYKEY'="",$$UP^XLFSTR(KEY)'=ONLYKEY QUIT
  . SET VALUE=$$TRIM^XLFSTR($GET(ARRAY("KEY-VALUE",KEY)))
  . QUIT:VALUE=""
  . KILL OUT SET OUT(1)="1^OK"
  . DO SCAN2FILE(.OUT,DFN,SECTION,KEY,VALUE)
  . IF +OUT(1)<0 DO  QUIT
  . . SET COUNTS("ERROR")=$GET(COUNTS("ERROR"))+1
  . . WRITE !,"DFN ",DFN," / ",TABLE," / ",KEY,": ",$PIECE(OUT(1),"^",2,999),!
  . IF +OUT(1)=0 SET COUNTS("EXISTS")=$GET(COUNTS("EXISTS"))+1 QUIT
  . SET COUNTS("ADDED")=$GET(COUNTS("ADDED"))+1
  QUIT
  ;
SCAN2FILE(OUT,DFN,SECTION,KEY,VALUE) ;" File a distinct value and its section in one transaction.
  IF $LENGTH(KEY)<2!($LENGTH(KEY)>80)!('$$VALIDKEY(KEY)) SET OUT(1)="-1^Invalid key name" QUIT
  IF (VALUE["^")!(VALUE="@")!($LENGTH(VALUE)>160)!(VALUE?.E1C.E) DO  QUIT
  . SET OUT(1)="-1^Value cannot be filed in the discrete VALUE field"
  NEW NODE,KEYIEN,ENTRY,EXISTS
  TSTART *:SERIAL
  DO
  . SET NODE=$GET(^TMG(22730.5,DFN,0))
  . IF NODE'="",$PIECE(NODE,"^")'=DFN SET OUT(1)="-1^Table data record does not match the patient" QUIT
  . SET KEYIEN=$$DISCMATCH(DFN,KEY,""),EXISTS=0,ENTRY=0
  . IF KEYIEN<0 SET OUT(1)="-1^Duplicate key name" QUIT
  . IF KEYIEN>0 DO
  . . FOR  SET ENTRY=$ORDER(^TMG(22730.5,DFN,1,KEYIEN,1,ENTRY)) QUIT:ENTRY'>0  DO  QUIT:EXISTS
  . . . SET EXISTS=($PIECE($GET(^TMG(22730.5,DFN,1,KEYIEN,1,ENTRY,0)),"^",2)=VALUE)
  . IF EXISTS=0 DO SETVAL(.OUT,DFN,DUZ,"P."_DUZ_"^"_KEY_"^"_VALUE,0,1)
  . QUIT:+OUT(1)<0
  . IF $$SECTION(DFN,KEYIEN)'=SECTION DO RENAMESECT(.OUT,DFN,KEY_"^"_SECTION)
  . IF EXISTS,+OUT(1)>0 SET OUT(1)="0^Already present"
  IF +OUT(1)<0 TROLLBACK -1
  ELSE  TCOMMIT
  QUIT
  ;
TEMP ;" Populate discrete table fixtures for TABLE,CAD only.
  NEW DFN,USER,OUT
  SET DFN=74267,USER=+$GET(DUZ)
  IF $PIECE($GET(^DPT(DFN,0)),"^")'="TABLE,CAD" DO  QUIT
  . WRITE !,"DFN 74267 does not match TABLE,CAD.",!
  IF USER'>0!('$DATA(^VA(200,USER,0))) DO  QUIT
  . WRITE !,"Set DUZ to a valid NEW PERSON IEN before running TEMP.",!
  SET OUT(1)="1^OK"
  TSTART *:SERIAL
  DO ENSURE(.OUT,DFN,USER,"^CARDIOLOGY@PROVIDER_TEAM^Dr. Patel")
  IF +OUT(1)>0 DO ENSURE(.OUT,DFN,USER,"^ECHO@STUDIES/PROCEDURES^Echo OK 1/1/2021")
  IF +OUT(1)<0 DO  QUIT
  . TROLLBACK -1
  . WRITE !,OUT(1),!
  TCOMMIT
  WRITE !,"Both TABLE,CAD test values are ready.",!
  QUIT
