TMGCHNG1 ;TMG/kst-Change Log Functions ; 10/15/24
         ;;1.0;TMG-LIB;**1**;10/15/24
 ;
 ;"TMG CHANGE LOG FUNCTIONS related to CPRS
 ;
 ;"~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--
 ;"Copyright (c) 10/10/2024  Kevin S. Toppenberg MD
 ;"
 ;"This file is part of the TMG LIBRARY, and may only be used in accordence
 ;" to license terms outlined in separate file TMGLICNS.m, which should
 ;" always be distributed with this file.
 ;"~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--~--
 ;
GTCHNGLG(TMGRESULT,TMGDUZ,CPRSVERSION) ;
 ;"Return HTML for all versions or for one version the user has not seen.
 SET TMGRESULT(0)="-1^NONE"
 NEW VERSION,VIEN,VIENS,SUB,DATE,DATES,NODE,IDX
 SET VERSION=""
 FOR  SET VERSION=$ORDER(^TMG(22760,"B",VERSION),-1) QUIT:VERSION=""  DO
 . IF VERSION'=CPRSVERSION,CPRSVERSION'="ALL" QUIT
 . SET VIEN=+$ORDER(^TMG(22760,"B",VERSION,0))
 . IF 'VIEN QUIT
 . IF CPRSVERSION'="ALL",$$SEEN(TMGDUZ,VIEN) QUIT
 . SET VIENS(VERSION)=VIEN,SUB=0
 . FOR  SET SUB=$ORDER(^TMG(22760,VIEN,1,SUB)) QUIT:SUB'>0  DO
 . . SET NODE=$GET(^TMG(22760,VIEN,1,SUB,0)),DATE=+$PIECE(NODE,"^")
 . . IF DATE>0 SET DATES(DATE,VERSION,SUB)=$PIECE(NODE,"^",2)
 IF '$DATA(DATES) QUIT
 SET IDX=0
 DO LOGHEAD(CPRSVERSION,.TMGRESULT,.IDX)
 ;"Order by the stored entry date across every version.
 SET DATE=""
 FOR  SET DATE=$ORDER(DATES(DATE),-1) QUIT:DATE=""  DO
 . SET VERSION=""
 . FOR  SET VERSION=$ORDER(DATES(DATE,VERSION),-1) QUIT:VERSION=""  DO
 . . SET VIEN=VIENS(VERSION),SUB=0
 . . FOR  SET SUB=$ORDER(DATES(DATE,VERSION,SUB)) QUIT:'SUB  DO
 . . . DO LOGROW(VERSION,VIEN,SUB,DATE,DATES(DATE,VERSION,SUB),.TMGRESULT,.IDX)
 SET TMGRESULT(IDX+1)="</tbody></table></div></body></html>"
 SET TMGRESULT(0)="1^CHANGES RETURNED"
 QUIT
 ;
LOGHEAD(VERSION,HTML,IDX) ;
 SET IDX=IDX+1,HTML(IDX)="<!doctype html><html lang='en'><head><meta http-equiv='X-UA-Compatible' content='IE=edge'>"
 SET IDX=IDX+1,HTML(IDX)="<meta charset='utf-8'><title>CPRS Change Log</title><style type='text/css'>"
 SET IDX=IDX+1,HTML(IDX)="body{margin:0;background:#edf3f7;color:#172d3d;font:14px/1.5 'Segoe UI',Tahoma,sans-serif;}"
 SET IDX=IDX+1,HTML(IDX)=".page{max-width:1120px;margin:0 auto;padding:14px;}.hero{background:#16374b;color:#fff;padding:16px 18px;border-radius:8px 8px 0 0;}"
 SET IDX=IDX+1,HTML(IDX)="h1{font-size:23px;line-height:1.2;margin:0;}.subtitle{color:#d1e8ee;margin-top:4px;}"
 SET IDX=IDX+1,HTML(IDX)="table{width:100%;border-collapse:collapse;background:#fff;border:1px solid #c9dae3;}"
 SET IDX=IDX+1,HTML(IDX)="th{text-align:left;background:#245569;color:#fff;font-size:13px;padding:9px 12px;}td{vertical-align:top;padding:11px 12px;border-top:1px solid #dce7ed;}"
 SET IDX=IDX+1,HTML(IDX)="tbody tr:nth-child(even){background:#f6fafc;}tbody tr:hover{background:#eef7f9;}.version,.date{width:1%;white-space:nowrap;}"
 SET IDX=IDX+1,HTML(IDX)=".date span{display:inline-block;border-radius:4px;padding:1px 6px;background:#dceeef;color:#1b4c59;font-weight:600;}"
 SET IDX=IDX+1,HTML(IDX)=".date{color:#435d6e;}.description{font-weight:600;word-wrap:break-word;}.toggle{position:absolute;width:1px;height:1px;opacity:0;}"
 SET IDX=IDX+1,HTML(IDX)=".control{display:inline-block;margin-top:6px;padding:2px 8px;border:1px solid #8fb9c4;border-radius:4px;color:#1a5364;background:#f1f9fa;cursor:pointer;}"
 SET IDX=IDX+1,HTML(IDX)=".control:hover,.toggle:focus + .control{outline:2px solid #24728a;}.open-label{display:none;}"
 SET IDX=IDX+1,HTML(IDX)=".toggle:not(:checked) ~ .details{display:none;}.toggle:checked + .control .closed-label{display:none;}.toggle:checked + .control .open-label{display:inline;}"
 SET IDX=IDX+1,HTML(IDX)=".details{margin-top:8px;padding:8px 12px;background:#eaf4f6;border-left:3px solid #4c8e9f;word-wrap:break-word;}"
 SET IDX=IDX+1,HTML(IDX)=".details h2{font-size:14px;color:#214e60;margin:6px 0 3px;}.details ul{margin:4px 0 9px;padding-left:21px;}.details li{margin:3px 0;}"
 SET IDX=IDX+1,HTML(IDX)=".details p{margin:4px 0;}code{font:0.95em Consolas,monospace;background:#dce9ee;padding:0 2px;}"
 SET IDX=IDX+1,HTML(IDX)="</style></head><body><div class='page'><div class='hero'><h1>CPRS Change Log</h1>"
 IF VERSION'="ALL" SET IDX=IDX+1,HTML(IDX)="<div class='subtitle'>What's new in "_$$LOGTEXT(VERSION)_"</div>"
 SET IDX=IDX+1,HTML(IDX)="</div><table><thead><tr><th scope='col'>Date</th><th scope='col'>Build Version</th><th scope='col'>Change</th></tr></thead><tbody>"
 QUIT
 ;
LOGROW(VERSION,VIEN,SUB,DATE,DESC,HTML,IDX) ;
 SET IDX=IDX+1,HTML(IDX)="<tr><td class='date'><span>"_$$LOGTEXT($$FMTE^XLFDT(DATE,"5D"))_"</span></td>"
 SET IDX=IDX+1,HTML(IDX)="<td class='version'>"_$$LOGTEXT(VERSION)_"</td><td>"
 SET IDX=IDX+1,HTML(IDX)="<div class='description'>"_$$LOGINLINE(DESC)_"</div>"
 NEW WP,I,LINE,N SET WP=$NAME(^TMG(22760,VIEN,1,SUB,2)),(I,N)=0
 NEW LINES
 FOR  SET I=$ORDER(@WP@(I)) QUIT:I'>0  DO
 . SET LINE=$GET(@WP@(I,0))
 . IF LINE'="" SET N=N+1,LINES(N)=LINE QUIT
 . IF N,$GET(LINES(N))'="" SET N=N+1,LINES(N)=""
 IF N,$GET(LINES(N))="" KILL LINES(N) SET N=N-1
 IF N DO
 . NEW ID SET ID="details-"_VIEN_"-"_SUB
 . SET IDX=IDX+1,HTML(IDX)="<input class='toggle' type='checkbox' id='"_ID_"' aria-controls='"_ID_"-panel'>"
 . SET IDX=IDX+1,HTML(IDX)="<label class='control' for='"_ID_"'><span class='closed-label'>&#9656; Show details</span><span class='open-label'>&#9662; Hide details</span></label>"
 . SET IDX=IDX+1,HTML(IDX)="<div class='details' id='"_ID_"-panel'>"
 . DO LOGDETAIL(DESC,.LINES,N,.HTML,.IDX)
 . SET IDX=IDX+1,HTML(IDX)="</div>"
 SET IDX=IDX+1,HTML(IDX)="</td></tr>"
 QUIT
 ;
LOGDETAIL(DESC,LINES,COUNT,HTML,IDX) ;
 ;"Import wraps long bullets across WP lines. Keep continuation text in the item.
 NEW I,LINE,INLIST SET INLIST=0
 FOR I=1:1:COUNT DO
 . SET LINE=LINES(I)
 . IF $EXTRACT(LINE,1,2)="- " DO  QUIT
 . . SET IDX=IDX+1,HTML(IDX)=$SELECT(INLIST:"</li>",1:"<ul>")_"<li>"_$$LOGINLINE($EXTRACT(LINE,3,$LENGTH(LINE)))_" "
 . . SET INLIST=1
 . IF LINE="",INLIST SET IDX=IDX+1,HTML(IDX)="</li></ul>",INLIST=0 QUIT
 . IF LINE="" QUIT
 . IF INLIST SET IDX=IDX+1,HTML(IDX)=$$LOGINLINE(LINE)_" " QUIT
 . IF $EXTRACT($GET(LINES(I+1)),1,2)="- " DO  QUIT
 . . IF I=1,LINE=DESC QUIT
 . . SET IDX=IDX+1,HTML(IDX)="<h2>"_$$LOGINLINE(LINE)_"</h2>"
 . SET IDX=IDX+1,HTML(IDX)="<p>"_$$LOGINLINE(LINE)_"</p>"
 IF INLIST SET IDX=IDX+1,HTML(IDX)="</li></ul>"
 QUIT
 ;
LOGINLINE(TEXT) ;
 ;"Render paired inline code and bold markers. Escape every text segment.
 NEW OUT,POS,MARK,LEN,STOP,TAG SET TEXT=$$LOGTEXT(TEXT),OUT="",POS=1
 FOR  QUIT:POS>$LENGTH(TEXT)  DO
 . SET MARK="",TAG=""
 . IF $EXTRACT(TEXT,POS)=$CHAR(96) SET MARK=$CHAR(96),TAG="code"
 . IF $EXTRACT(TEXT,POS,POS+1)="**" SET MARK="**",TAG="strong"
 . SET LEN=$LENGTH(MARK),STOP=0
 . IF LEN SET STOP=$FIND(TEXT,MARK,POS+LEN)
 . IF STOP DO  QUIT
 . . SET OUT=OUT_"<"_TAG_">"_$EXTRACT(TEXT,POS+LEN,STOP-LEN-1)_"</"_TAG_">",POS=STOP
 . SET OUT=OUT_$EXTRACT(TEXT,POS),POS=POS+1
 QUIT OUT
 ;
LOGTEXT(TEXT) ;
 ;"Emit ASCII HTML entities for stored UTF-8 and legacy single-byte text.
 NEW OUT,I,B,J,N,CODE,NEXT,VALID SET OUT="",I=1
 FOR  QUIT:I>$ZLENGTH(TEXT)  DO
 . SET B=$ZASCII(TEXT,I),I=I+1
 . IF B=38 SET OUT=OUT_"&amp;" QUIT
 . IF B=60 SET OUT=OUT_"&lt;" QUIT
 . IF B=62 SET OUT=OUT_"&gt;" QUIT
 . IF B<128 SET OUT=OUT_$ZCHAR(B) QUIT
 . SET N=$SELECT(B'<194&(B'>223):1,B'<224&(B'>239):2,B'<240&(B'>244):3,1:0)
 . SET CODE=B,VALID=(N>0)&(I+N-1'>$ZLENGTH(TEXT))
 . IF VALID DO
 . . SET CODE=B#$SELECT(N=1:32,N=2:16,1:8)
 . . FOR J=0:1:N-1 DO  QUIT:'VALID
 . . . SET NEXT=$ZASCII(TEXT,I+J)
 . . . IF NEXT<128!(NEXT>191) SET VALID=0 QUIT
 . . . SET CODE=(CODE*64)+NEXT-128
 . . IF CODE<$SELECT(N=1:128,N=2:2048,1:65536)!(CODE>1114111) SET VALID=0
 . . IF CODE'<55296,CODE'>57343 SET VALID=0
 . IF VALID SET I=I+N
 . ELSE  SET CODE=B
 . SET OUT=OUT_"&#"_CODE_";"
 QUIT OUT
 ;
SEEN(TMGDUZ,VERSIDX)  ;"HAS THE USER SEEN THIS? IF NOT RETURN 0 (AND SET TO SHOWN), IF SO RETURN 1
 NEW TMGRESULT SET TMGRESULT=0
 NEW ONEDUZ SET ONEDUZ=0
 FOR  SET ONEDUZ=$O(^TMG(22760,VERSIDX,2,"B",ONEDUZ)) QUIT:ONEDUZ'>0  DO
 . IF ONEDUZ=TMGDUZ SET TMGRESULT=1
 IF TMGRESULT=0 DO
 . ;"HERE SET THE USER AS SEEN
 . KILL TMGFDA,TMGIEN,TMGMSG
 . NEW IENS SET IENS="+1,"_VERSIDX_","
 . SET TMGFDA(22760.02,IENS,.01)=TMGDUZ
 . DO UPDATE^DIE("","TMGFDA","TMGIEN","TMGMSG")
 . IF $DATA(TMGMSG) DO  QUIT TMGRESULT
 . . ;"IGNORE SET RESULT="-1^"_$$GETERRST^TMGDEBU2(.TMGMSG)
 QUIT TMGRESULT
 ;"
CheckFileLock(fileNumber)  ;"This example came from BastionGPT
    new lockRef,isLocked
    set lockRef="^DIC("_fileNumber_")"
    set isLocked=0
    lock +@lockRef:1  ; Attempt to lock the file's global node with a 1-second timeout
    if '$test do
    . set isLocked=1  ; Lock failed, so it is locked by another process
    else  do
    . lock -@lockRef  ; Lock succeeded, release it immediately
    quit isLocked
    ;"
IMPORTCPRS(CPRSVERSION,RESULT) ;
 ;"Import the project changelog. Default to the Win32 Debug FileDescription.
 NEW ROOT,VERSION
 SET ROOT="/mnt/WinPublic/vista/TMGCPRS_v30A_Delphi12/"
 SET VERSION=$GET(CPRSVERSION)
 IF VERSION="" SET VERSION=$$CPRSVER(ROOT_"CPRS-Chart/CPRSChart.dproj")
 IF VERSION="" DO  QUIT
 . KILL RESULT
 . SET RESULT(0)="-1^Cannot determine the Win32 Debug FileDescription. Supply the CPRS version explicitly."
 DO IMPORTLOG(ROOT_"changelog.md",VERSION,.RESULT)
 SET RESULT("VERSION")=VERSION
 QUIT
 ;
CPRSVER(PROJECT) ;
 ;"Read the Win32 Debug property group. Match fFrame's first-token rule.
 NEW SOURCE,OPTIONS,IDX,LINE,VERSION,INDEBUG,KEYS
 SET OPTIONS("OVERFLOW")=1
 IF '$$HFS2ARFP^TMGIOUT3(PROJECT,"SOURCE",.OPTIONS) QUIT ""
 SET (IDX,INDEBUG)=0,VERSION=""
 FOR  SET IDX=$ORDER(SOURCE(IDX)) QUIT:'IDX  DO  QUIT:VERSION'=""
 . SET LINE=SOURCE(IDX)
 . IF LINE["<PropertyGroup" SET INDEBUG=(LINE["'$(Cfg_2_Win32)'!=''") QUIT
 . IF LINE["</PropertyGroup>" SET INDEBUG=0 QUIT
 . IF 'INDEBUG QUIT
 . IF LINE'["<VerInfo_Keys>" QUIT
 . SET KEYS=";"_$PIECE($PIECE(LINE,"<VerInfo_Keys>",2),"</VerInfo_Keys>")
 . SET VERSION=$PIECE($PIECE($PIECE(KEYS,";FileDescription=",2),";")," ")
 IF VERSION["$(" QUIT ""
 QUIT VERSION
 ;
IMPORTLOG(PATH,CPRSVERSION,RESULT) ;
 ;"Import a server-side changelog.md into file 22760 for one CPRS version.
 ;"If the file has build markers, select only the requested build.
 ;"Example: DO IMPORTLOG^TMGCHNG1("/path/changelog.md","version",.RESULT)
 ;"RESULT(0) is 1 on success or -1^message on failure.
 ;"RESULT("ADDED"/"UPDATED"/"UNCHANGED") counts calendar days.
 KILL RESULT
 SET RESULT(0)="-1^Supply a file path and a CPRS version."
 IF $GET(PATH)="" QUIT
 IF $GET(CPRSVERSION)="" QUIT
 IF CPRSVERSION="ALL"!($LENGTH(CPRSVERSION)>30)!(CPRSVERSION["^") QUIT
 IF $TLEVEL SET RESULT(0)="-1^Run IMPORTLOG outside a transaction." QUIT
 NEW SOURCE,OPTIONS,DAYS,ERROR
 SET OPTIONS("OVERFLOW")=1
 IF '$$HFS2ARFP^TMGIOUT3(PATH,"SOURCE",.OPTIONS) SET RESULT(0)="-1^Cannot read "_PATH QUIT
 DO IMPPARSE(.SOURCE,.DAYS,.ERROR,CPRSVERSION)
 IF ERROR'="" SET RESULT(0)="-1^"_ERROR QUIT
 LOCK +^TMG(22760,"IMPORTLOG"):5
 IF '$TEST SET RESULT(0)="-1^Another changelog import is in progress." QUIT
 NEW $ETRAP SET $ETRAP="DO IMPTRAP^TMGCHNG1"
 TSTART *:SERIAL
 DO IMPFILE(CPRSVERSION,.DAYS,.RESULT,.ERROR)
 IF ERROR'="" DO
 . TROLLBACK
 . KILL RESULT
 . SET RESULT(0)="-1^"_ERROR
 ELSE  DO
 . TCOMMIT
 . SET RESULT(0)=1
 LOCK -^TMG(22760,"IMPORTLOG")
 QUIT
 ;
IMPTRAP ;
 IF $TLEVEL TROLLBACK
 LOCK -^TMG(22760,"IMPORTLOG")
 QUIT
 ;
IMPPARSE(SOURCE,DAYS,ERROR,CPRSVERSION) ;
 ;"Combine the selected build's headings in source order. A date range files under its last day.
 NEW IDX,LINE,DAY,COUNT,EMDASH,ENDASH,PREFIX,SECTION,MATCHED
 SET EMDASH=$ZCHAR(226,128,148),ENDASH=$ZCHAR(226,128,147)
 SET PREFIX="Build version:"
 SET (IDX,DAY,MATCHED)=0,(ERROR,SECTION)=""
 FOR  SET IDX=$ORDER(SOURCE(IDX)) QUIT:'IDX  DO  QUIT:ERROR'=""
 . SET LINE=SOURCE(IDX)
 . IF $EXTRACT(LINE,$LENGTH(LINE))=$CHAR(13) SET LINE=$EXTRACT(LINE,1,$LENGTH(LINE)-1)
 . IF $EXTRACT(LINE,1,$LENGTH(PREFIX))=PREFIX DO  QUIT
 . . IF SECTION="",$DATA(DAYS) SET ERROR="Place a build version before the first dated entry." QUIT
 . . SET SECTION=$EXTRACT(LINE,$LENGTH(PREFIX)+2,$LENGTH(LINE))
 . . IF $EXTRACT(LINE,$LENGTH(PREFIX)+1)'=" "!(SECTION="")!(SECTION="ALL")!($LENGTH(SECTION)>30)!(SECTION[" ")!(SECTION[$CHAR(9))!(SECTION["^") DO  QUIT
 . . . SET ERROR="Invalid build version on line "_IDX_"."
 . . IF SECTION=CPRSVERSION SET MATCHED=1
 . . SET DAY=0
 . IF SECTION'="",SECTION'=CPRSVERSION QUIT
 . IF $EXTRACT(LINE,1,3)="## " DO  QUIT
 . . NEW HEADER,DATES,START,FINISH,FIRST,LAST,TITLE
 . . SET HEADER=$EXTRACT(LINE,4,$LENGTH(LINE))
 . . SET DATES=$PIECE(HEADER," "_EMDASH_" "),TITLE=$PIECE(HEADER," "_EMDASH_" ",2,999)
 . . SET START=$PIECE(DATES,ENDASH),FINISH=$PIECE(DATES,ENDASH,2)
 . . SET FIRST=$$IMPDATE(START),LAST=FIRST
 . . IF FINISH'="" SET LAST=$$IMPDATE($EXTRACT(START,1,8)_FINISH)
 . . IF 'FIRST!(LAST<FIRST)!(TITLE="")!(TITLE["^")!($ZLENGTH(TITLE)>170) DO  QUIT
 . . . SET ERROR="Invalid changelog heading on line "_IDX_"."
 . . IF DATES'=START,FINISH'?2N SET ERROR="Invalid date range on line "_IDX_"." QUIT
 . . SET DAY=LAST,COUNT=+$GET(DAYS(DAY,"COUNT"))+1,DAYS(DAY,"COUNT")=COUNT
 . . SET DAYS(DAY,"TITLE",COUNT)=TITLE
 . . IF COUNT>1 DO IMPWPLN(.DAYS,DAY,"")
 . . DO IMPWPLN(.DAYS,DAY,TITLE_$SELECT(DATES'=START:" ("_DATES_")",1:""))
 . IF DAY,LINE'="" DO IMPWPLN(.DAYS,DAY,LINE)
 IF ERROR="",SECTION'="",'MATCHED SET ERROR="No changelog section for build "_CPRSVERSION_"."
 IF ERROR="",'$DATA(DAYS) SET ERROR="No dated changelog entries found."
 QUIT
 ;
IMPDATE(ISO) ;
 IF ISO'?4N1"-"2N1"-"2N QUIT 0
 NEW DATE
 DO DT^DILF("X",$EXTRACT(ISO,6,7)_"/"_$EXTRACT(ISO,9,10)_"/"_$EXTRACT(ISO,1,4),.DATE)
 QUIT $SELECT($GET(DATE)>0:DATE,1:0)
 ;
IMPWPLN(DAYS,DAY,LINE) ;
 ;"Wrap long Markdown lines for the FileMan word-processing field.
 NEW POS,LEN,NEXT
 SET NEXT=+$ORDER(DAYS(DAY,"WP",""),-1)+1
 FOR  QUIT:$ZLENGTH(LINE)'>245  DO
 . SET LEN=245
 . FOR  QUIT:$ZASCII(LINE,LEN+1)<128!($ZASCII(LINE,LEN+1)>191)  SET LEN=LEN-1
 . SET POS=LEN
 . FOR  QUIT:POS<2  QUIT:$ZEXTRACT(LINE,POS)=" "  SET POS=POS-1
 . IF POS<2 SET POS=LEN+1
 . SET DAYS(DAY,"WP",NEXT)=$ZEXTRACT(LINE,1,POS-1),NEXT=NEXT+1
 . SET LINE=$ZEXTRACT(LINE,POS+$SELECT($ZEXTRACT(LINE,POS)=" ":1,1:0),$ZLENGTH(LINE))
 SET DAYS(DAY,"WP",NEXT)=LINE
 QUIT
 ;
IMPFILE(VERSION,DAYS,RESULT,ERROR) ;
 NEW VIEN,MSG,FDA,IENS,DAY,SUB,EXISTING,CALDATE
 SET (RESULT("ADDED"),RESULT("UPDATED"),RESULT("UNCHANGED"))=0
 SET VIEN=+$ORDER(^TMG(22760,"B",VERSION,0))
 IF VIEN,$ORDER(^TMG(22760,"B",VERSION,VIEN)) SET ERROR="Duplicate CPRS version "_VERSION_"." QUIT
 IF 'VIEN DO
 . SET FDA(22760,"+1,",.01)=VERSION
 . DO UPDATE^DIE("E","FDA","IENS","MSG")
 . SET VIEN=+$GET(IENS(1))
 . IF 'VIEN SET ERROR="Cannot add version "_VERSION_". "_$$GETERRST^TMGDEBU2(.MSG)
 QUIT:ERROR'=""
 ;"Match by calendar date even if an older entry includes a time.
 SET SUB=0
 FOR  SET SUB=$ORDER(^TMG(22760,VIEN,1,SUB)) QUIT:SUB'>0  DO
 . SET CALDATE=$PIECE($GET(^TMG(22760,VIEN,1,SUB,0)),"^")\1
 . IF $DATA(DAYS(CALDATE)) SET EXISTING(CALDATE,SUB)=""
 SET DAY=0
 FOR  SET DAY=$ORDER(DAYS(DAY)) QUIT:'DAY  DO  QUIT:ERROR'=""
 . SET SUB=+$ORDER(EXISTING(DAY,0))
 . IF SUB,$ORDER(EXISTING(DAY,SUB)) SET ERROR="Multiple existing entries on "_$$EXTDATE^TMGDATE(DAY,1)_"." QUIT
 . DO IMPDAY(VIEN,SUB,DAY,.DAYS,.RESULT,.ERROR)
 QUIT
 ;
IMPDAY(VIEN,SUB,DAY,DAYS,RESULT,ERROR) ;
 NEW TITLE,DESC,IDX,WP,FDA,IENS,MSG
 SET DESC=DAYS(DAY,"TITLE",1),IDX=1
 FOR  SET IDX=$ORDER(DAYS(DAY,"TITLE",IDX)) QUIT:'IDX  DO  QUIT:$ZLENGTH(TITLE)>170
 . SET TITLE=DESC_"; "_DAYS(DAY,"TITLE",IDX)
 . IF $ZLENGTH(TITLE)'>170 SET DESC=TITLE
 IF SUB,$$IMPSAME(VIEN,SUB,DAY,DESC,.DAYS) SET RESULT("UNCHANGED")=RESULT("UNCHANGED")+1 QUIT
 MERGE WP=DAYS(DAY,"WP")
 SET IENS=$SELECT(SUB:SUB,1:"+1")_","_VIEN_","
 SET FDA(22760.01,IENS,1)=DESC,FDA(22760.01,IENS,2)="WP"
 IF SUB DO FILE^DIE("","FDA","MSG")
 ELSE  DO
 . SET FDA(22760.01,IENS,.01)=DAY
 . DO UPDATE^DIE("","FDA","IENS","MSG")
 IF $DATA(MSG("DIERR")) SET ERROR=$$EXTDATE^TMGDATE(DAY,1)_": "_$$GETERRST^TMGDEBU2(.MSG) QUIT
 IF 'SUB,'$GET(IENS(1)) SET ERROR="No entry created for "_$$EXTDATE^TMGDATE(DAY,1)_"." QUIT
 SET IDX=$SELECT(SUB:"UPDATED",1:"ADDED"),RESULT(IDX)=RESULT(IDX)+1
 QUIT
 ;
IMPSAME(VIEN,SUB,DAY,DESC,DAYS) ;
 IF $PIECE($GET(^TMG(22760,VIEN,1,SUB,0)),"^",2)'=DESC QUIT 0
 NEW OLD,NEW,SAME
 SET (OLD,NEW)=0,SAME=1
 FOR  DO  QUIT:'SAME!'NEW
 . SET OLD=+$ORDER(^TMG(22760,VIEN,1,SUB,2,OLD)),NEW=+$ORDER(DAYS(DAY,"WP",NEW))
 . IF ('OLD)'=('NEW) SET SAME=0 QUIT
 . IF NEW,$GET(^TMG(22760,VIEN,1,SUB,2,OLD,0))'=DAYS(DAY,"WP",NEW) SET SAME=0
 QUIT SAME
 ;
