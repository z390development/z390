@echo off
REM ASSEMBLE, LINK, EXECUTE CATALOG LOAD AND WALK TEST
rem %0 in z390\vsam2\bat; switch to z390
pushd %~dps0..\..

SET VSAMPATH=vsam2
SET ZVSAM=ZVSAM(2)

SET RC=0
CALL bat\asmlg %VSAMPATH%\mlc\TESTVCAT SYS390(%VSAMPATH%\mlc+linklib) %ZVSAM%
SET RC=%ERRORLEVEL%
IF %RC% NEQ 0 (
    SET ERRMSG=ERROR IN TESTVCAT
	GOTO errmsg
)

:return
popd
exit /b %RC%
:errmsg
echo ERROR: %ERRMSG%
SET RC=8
GOTO return
