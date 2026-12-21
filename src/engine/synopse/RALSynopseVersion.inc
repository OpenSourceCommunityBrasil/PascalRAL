{ The mORMot2 this RAL line builds against: 2.4 stable, commit 2.4.13372
  (mormot.commit.inc). The master of mORMot2 moves on with breaking changes -
  THttpApiServer left mormot.net.server, THttpClientSocket.KeepAlive went from
  boolean to milliseconds, options and units appeared and went - and RAL 1.2
  follows none of them. Nothing else is supported: the compiler stops here,
  with this message, instead of in the middle of the engine.

  Include it after the mormot.core.base unit is in scope.

  RAL_MORMOT2_ANY switches the check off, for whoever wants to port the engine
  to another mORMot2 and takes the compile errors that follow. }
{$IFNDEF RAL_MORMOT2_ANY}
  {$IFDEF FPC}
  { FPC does not compare strings in a conditional directive: the constant array below has an
    upper bound of -1 - a compile error - unless the version is the stable
    one. Read the NAME of the type in the error. }
  type
    RAL_1_2_Requires_mORMot2_2_4_Stable_Commit_13372_See_RALSynopseVersion_inc =
      array[0..Ord(SYNOPSE_FRAMEWORK_VERSION = '2.4.13372') - 1] of Byte;
  {$ELSE}
    {$IF SYNOPSE_FRAMEWORK_VERSION <> '2.4.13372'}
      {$MESSAGE ERROR 'PascalRAL 1.2 supports only mORMot2 2.4 stable (commit 2.4.13372, SYNOPSE_FRAMEWORK_VERSION in mormot.commit.inc). Use that version, or define RAL_MORMOT2_ANY to try another one at your own risk.'}
    {$IFEND}
  {$ENDIF}
{$ENDIF}
