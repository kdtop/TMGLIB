TMGMSG02 ;TMG/kst/CPRS INTER-APPLICATION MESSAGING ;11/25/26
         ;;1.0;TMG-LIB;**1**;11/25/26
 ;
 ;"~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--
 ;"Copyright (c) 11/25/26  Kevin S. Toppenberg MD
 ;"
 ;"This file is part of the TMG LIBRARY, and may only be used in accordence
 ;" to license terms outlined in separate file TMGLICNS.m, which should 
 ;" always be distributed with this file.
 ;"~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--
 ;
TEST  ;"Interactive test of the CPRS messaging RPC.
  NEW FROM,CHOICE,MENU,PARAMS,RESULT,DATA,DEST,TIMEOUT,TEXT,NEWID
  NEW DFN,TIUIEN,REQDUZ,REQNAME
  SET FROM="" WRITE !,"Please enter a client ID to use: " READ FROM:300 WRITE !
  IF '$TEST!(FROM="")!(FROM["^") QUIT
  FOR  DO  QUIT:CHOICE="^"
  . KILL MENU SET MENU(0)="CPRS message board -- working ID: "_FROM
  . SET MENU(1)="Post a message"_$CHAR(9)_"POST"
  . SET MENU(2)="List active IDs"_$CHAR(9)_"LIST"
  . SET MENU(3)="Get messages"_$CHAR(9)_"GET"
  . SET MENU(4)="Change working ID"_$CHAR(9)_"ID"
  . SET MENU(5)="Dump message board"_$CHAR(9)_"DUMP"
  . SET MENU(6)="Request note closure"_$CHAR(9)_"NOTE"
  . SET MENU(7)="Quit"_$CHAR(9)_"^"
  . SET CHOICE=$$MENU^TMGUSRI2(.MENU,"^")
  . IF CHOICE="^" QUIT
  . IF CHOICE="ID" DO  QUIT
  . . SET NEWID="" WRITE !,"New working client ID: " READ NEWID:300 WRITE !
  . . IF '$TEST!(NEWID="")!(NEWID="^") QUIT
  . . SET FROM=NEWID
  . IF CHOICE="DUMP" DO  QUIT
  . . IF '$DATA(^XTMP("TMG CPRS MSG")) WRITE !,"Message board is empty.",! QUIT
  . . ZWRITE ^XTMP("TMG CPRS MSG",*)
  . SET PARAMS=CHOICE
  . IF CHOICE="NOTE" DO  QUIT:PARAMS=""
  . . SET PARAMS="",REQDUZ=+$GET(DUZ)
  . . IF REQDUZ'>0 WRITE !,"Set DUZ to your VistA user before sending a note request.",! QUIT
  . . SET REQNAME=$$GET1^DIQ(200,REQDUZ_",",.01)
  . . IF REQNAME="" WRITE !,"No VistA user name found for DUZ ",REQDUZ,".",! QUIT
  . . SET DEST="" WRITE !,"Destination CPRS client ID (* for all, 30 seconds): " READ DEST:300 WRITE !
  . . IF '$TEST!(DEST="")!(DEST["^") QUIT
  . . SET DFN="" WRITE "Patient DFN: " READ DFN:300 WRITE !
  . . IF '$TEST!(DFN="^") QUIT
  . . IF (DFN'?1.N)!(DFN'>0) WRITE !,"Enter a positive numeric DFN.",! QUIT
  . . SET TIUIEN="" WRITE "TIU note IEN: " READ TIUIEN:300 WRITE !
  . . IF '$TEST!(TIUIEN="^") QUIT
  . . IF (TIUIEN'?1.N)!(TIUIEN'>0) WRITE !,"Enter a positive numeric TIU IEN.",! QUIT
  . . SET TEXT="NEED NOTE ACCESS:"_(+DFN)_","_(+TIUIEN)_","_REQDUZ_","_REQNAME
  . . SET TIMEOUT=$SELECT(DEST="*":30,1:"")
  . . SET PARAMS="POST:"_DEST_"^"_TIMEOUT_"^"_TEXT
  . IF CHOICE="POST" DO  QUIT:PARAMS=""
  . . SET DEST="" WRITE !,"Destination ID (* for all): " READ DEST:300 WRITE !
  . . IF '$TEST!(DEST="")!(DEST="^") SET PARAMS="" QUIT
  . . SET TIMEOUT="" WRITE "Timeout in seconds (default 60): " READ TIMEOUT:300 WRITE !
  . . IF '$TEST!(TIMEOUT="^") SET PARAMS="" QUIT
  . . SET TEXT="" WRITE "Message: " READ TEXT:300 WRITE !
  . . IF '$TEST!(TEXT="")!(TEXT="^") SET PARAMS="" QUIT
  . . SET PARAMS="POST:"_DEST_"^"_TIMEOUT_"^"_TEXT
  . IF (CHOICE'="POST"),(CHOICE'="LIST"),(CHOICE'="GET"),(CHOICE'="NOTE") QUIT
  . KILL RESULT,DATA
  . DO CPRSMSG(.RESULT,FROM,PARAMS,.DATA)
  . IF '$DATA(RESULT) WRITE !,"No results.",! QUIT
  . ZWRITE RESULT
  QUIT
  ;
CPRSMSG(TMGRESULT,FROM,PARAMS,DATA)  ;"RPC: TMG CPRS MSG
  ;"PURPOSE: Temporary message board for CPRS instances.
  ;"INPUT: FROM = client identifier. Must not include a caret or control characters.
  ;"       PARAMS - Command to run. Format: CMD:<data>^<data>^<data>...
  ;"       DATA is reserved for future use.
  ;"OUTPUT: TMGRESULT(1)=1^OK or -1^error.
  ;"        TMGRESULT(#)=<RESULTS>  See details per command.
  ;"COMMANDS:
  ;"  CMD="POST"   -- post a MESSAGE.
  ;"     PARAMS PIECE#1: Destination identifier, or '*' for all
  ;"     PARAMS PIECE#2: # -- Specify number of seconds of timeout.  Default is 60 sec
  ;"     PARAMS PIECE#3-999: Text of the message
  ;"     NOTE: After posting message, an automatic GET will also be executed
  ;" 
  ;"  CMD="LIST"  -- return a list of active ID's
  ;"     PARAMS -- not used
  ;"     TMGRESULT(#)='[LIST]'
  ;"     TMGRESULT(#)=<ID>^<last fmdt alive>
  ;"     TMGRESULT(#)=<ID>^<last fmdt alive>
  ;"     NOTE: After getting LIST, an automatic GET will also be executed
  ;" 
  ;"  CMD="GET"  --  returns messages relevant to sender
  ;"     PARAMS -- not used
  ;"     TMGRESULT(#)='[MESSAGES for <id>]'
  ;"     TMGRESULT(#)=<sender id> ^ Text of message.  
  ;"     TMGRESULT(#)='[MESSAGES for *]'
  ;"     TMGRESULT(#)=<sender id> ^ Text of message.
  ;
  
  ;"Data structure of message board
  ;"  ^XTMP("TMG CPRS MSG",0)= purge date ^ creation date ^ description
  ;"  ^XTMP("TMG CPRS MSG","STATUS",client-id)  = <last check-in fmdt>
  ;"  ^XTMP("TMG CPRS MSG","MSG",client-id or '*',#) = <expiration fmdt> ^ <sender> ^ <message details>
  ;"  ^XTMP("TMG CPRS MSG","MSG","*",#,"SEEN",client-id) = 1 after retrieval
  ;
  ;"NOTES:
  ;"-- Direct messages are removed on retrieval. A broadcast is returned once
  ;"   per client ID and remains available to other clients until expiration.
  ;"   Expiration removes the broadcast and its SEEN records together.
  ;
  NEW ROOT,ID,ITEM,SEC,ACT,TARGET,TEXT,I,OUT
  ;"NEW TMGDEBUG SET TMGDEBUG=0
  ;"NEW REF SET REF=$NAME(^TMG("TMP","TMGMSG02"))
  ;"IF TMGDEBUG=1 DO
  ;". SET FROM=$GET(@REF@("FROM"))
  ;". SET PARAMS=$GET(@REF@("PARAMS"))
  ;". KILL DATA MERGE DATA=@REF@("DATA")
  ;"ELSE  DO
  ;". KILL @REF
  ;". SET @REF@("FROM")=$GET(FROM)
  ;". SET @REF@("PARAMS")=$GET(PARAMS)
  ;". MERGE @REF@("DATA")=DATA
  ;
  KILL TMGRESULT
  NEW ERR SET ERR=""
  SET TMGRESULT(1)="1^OK"  ;"default to success
  SET ROOT="TMG CPRS MSG"
  LOCK +^XTMP(ROOT):5
  IF '$TEST SET ERR="Message board busy" GOTO CPMDN2
  NEW NOW SET NOW=$$NOW^XLFDT
  ;"Validate FROM identifier
  SET FROM=$GET(FROM)
  IF FROM="" SET ERR="Sender identifier is required" GOTO CPMDN
  IF FROM="*" SET ERR="Invalid sender identifier.  Got ["_FROM_"]" GOTO CPMDN
  IF $LENGTH($GET(FROM))>80 SET ERR="Sender identifier is too long" GOTO CPMDN
  FOR I=1:1:$LENGTH(FROM) DO  QUIT:ERR'=""  
  . SET TEXT=$EXTRACT(FROM,I)
  . IF (TEXT="^")!($ASCII(TEXT)<32)!($ASCII(TEXT)=127) DO  QUIT
  . . SET ERR="Invalid sender identifier.  Got ["_FROM_"]"
  IF ERR'="" GOTO CPMDN
  ;"-------------------------------
  DO SETALIVE(ROOT,FROM,NOW)  ;"Update alive status
  DO MANAGE(ROOT,NOW) ;" Remove any expired messages or stale status entries
  ;  
  SET PARAMS=$GET(PARAMS)
  NEW CMD SET CMD=$PIECE(PARAMS,":",1),PARAMS=$PIECE(PARAMS,":",2,999)
  ;    
  IF CMD="POST" DO  GOTO:(ERR'="") CPMDN
  . NEW DEST SET DEST=$PIECE(PARAMS,"^",1) 
  . IF DEST="" DO  QUIT
  . . SET ERR="No destination identifier provided"
  . NEW TIMEOUT SET TIMEOUT=$PIECE(PARAMS,"^",2) 
  . IF TIMEOUT'>0 SET TIMEOUT=60
  . NEW TEXT SET TEXT=$PIECE(PARAMS,"^",3,999)
  . IF TEXT="" DO  QUIT
  . . SET ERR="No message found to post"
  . DO POST(ROOT,FROM,DEST,NOW,TIMEOUT,TEXT)
  . SET CMD="GET"  ;"After posting, also retrieve messages
  ;
  IF CMD="LIST" DO  GOTO:(ERR'="") CPMDN
  . DO LIST(ROOT,FROM,.TMGRESULT) ;"Return listing of all alive ID's
  . SET CMD="GET"  ;"After LISTing, also retrieve messages
  ;
  IF CMD="GET" DO  GOTO CPMDN
  . DO GETALL(ROOT,FROM,.TMGRESULT)    
  ;
  ELSE  DO  GOTO CPMDN
  . SET ERR="Unrecognized command.  Got ["_CMD_"]"
  ;
CPMDN ;  
  LOCK -^XTMP(ROOT)
CPMDN2 ;  
  IF ERR'="" SET TMGRESULT(1)="-1^"_ERR
  QUIT
  ;
SETALIVE(ROOT,ID,NOW)  ;"Update alive status
  SET ^XTMP(ROOT,"STATUS",ID)=NOW
  QUIT
  ;
MANAGE(ROOT,NOW) ;
  NEW TODAY SET TODAY=$$DT^XLFDT()
  NEW PURGE SET PURGE=$$FMADD^XLFDT(TODAY,2)
  IF '$DATA(^XTMP(ROOT,0)) DO
  . SET ^XTMP(ROOT,0)=PURGE_"^"_TODAY_"^TMG CPRS MESSAGE BOARD"
  ELSE  DO
  . SET $PIECE(^XTMP(ROOT,0),"^",1)=PURGE
  NEW ID SET ID=""
  FOR  SET ID=$ORDER(^XTMP(ROOT,"MSG",ID)) QUIT:ID=""  DO
  . NEW JDX SET JDX=0
  . FOR  SET JDX=$ORDER(^XTMP(ROOT,"MSG",ID,JDX)) QUIT:JDX'>0  DO
  . . NEW EXP SET EXP=+$GET(^XTMP(ROOT,"MSG",ID,JDX))
  . . IF EXP>NOW QUIT  ;"If expiration is still in future, quit
  . . KILL ^XTMP(ROOT,"MSG",ID,JDX)  ;"Kill expired messages.  
  NEW ID SET ID=""
  FOR  SET ID=$ORDER(^XTMP(ROOT,"STATUS",ID)) QUIT:ID=""  DO
  . NEW LAST SET LAST=$GET(^XTMP(ROOT,"STATUS",ID))
  . NEW DELTA SET DELTA=$$FMDIFF^XLFDT(NOW,LAST,2)  ;"Diff in # seconds
  . IF DELTA<120 QUIT
  . KILL ^XTMP(ROOT,"STATUS",ID)   ;"Kill status if a client hasn't checked in by 2 minutes. 
  QUIT
  ;
POST(ROOT,FROM,DEST,NOW,SEC,TEXT) ;" Store one broadcast. Caller holds the board lock.
  NEW IDX SET IDX=$ORDER(^XTMP(ROOT,"MSG",DEST,""),-1)+1
  NEW EXPIRE SET EXPIRE=$$FMADD^XLFDT(NOW,0,0,0,SEC)
  SET ^XTMP(ROOT,"MSG",DEST,IDX)=EXPIRE_"^"_FROM_"^"_TEXT
  QUIT
  ;  
GETALL(ROOT,ID,TMGRESULT) ;"Get messages for user <ID> and "*" messages
  DO GET(ROOT,ID,.TMGRESULT,ID)
  DO GET(ROOT,"*",.TMGRESULT,ID)
  QUIT
  ;
GET(ROOT,ID,TMGRESULT,CLIENTID) ;"Get messages for <ID>. Caller holds the board lock.
  NEW IDX SET IDX=$ORDER(TMGRESULT(""),-1)+1
  SET TMGRESULT(IDX)="[MESSAGES for "_ID_"]",IDX=IDX+1
  NEW JDX SET JDX=""
  FOR  SET JDX=$ORDER(^XTMP(ROOT,"MSG",ID,JDX)) QUIT:JDX'>0  DO
  . NEW TEXT SET TEXT=$GET(^XTMP(ROOT,"MSG",ID,JDX)) QUIT:TEXT=""
  . IF ID="*",$DATA(^XTMP(ROOT,"MSG",ID,JDX,"SEEN",CLIENTID)) QUIT
  . SET TMGRESULT(IDX)=$PIECE(TEXT,"^",2,999),IDX=IDX+1
  . IF ID="*" SET ^XTMP(ROOT,"MSG",ID,JDX,"SEEN",CLIENTID)=1 QUIT
  . KILL ^XTMP(ROOT,"MSG",ID,JDX)
  QUIT 
  ;
LIST(ROOT,ID,TMGRESULT) ;"Return listing of all alive ID's
  NEW IDX SET IDX=$ORDER(TMGRESULT(""),-1)+1
  SET TMGRESULT(IDX)="[LIST]",IDX=IDX+1
  NEW ANID SET ANID=""
  FOR  SET ANID=$ORDER(^XTMP(ROOT,"STATUS",ANID)) QUIT:ANID=""  DO
  . IF ANID=ID QUIT  ;"skip self
  . NEW LAST SET LAST=$GET(^XTMP(ROOT,"STATUS",ANID))
  . SET TMGRESULT(IDX)=ANID_"^"_LAST,IDX=IDX+1
  QUIT