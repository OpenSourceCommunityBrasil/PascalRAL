/// Compiler, platform and feature directives shared by every PascalRAL unit.
{$DEFINE PascalRAL}
{.$DEFINE RAL_DEBUG} (* Internal debugging directive *)

(* IFEND directives: they must stay at the top of the file *)

{$IFNDEF FPC}
  {$IF CompilerVersion > 23}
    {$LEGACYIFEND ON}
  {$IFEND}
{$ENDIF}

(* End of IFEND Directives *)
(******************************************************************************)

(* Language definition *)

{$DEFINE LANG_ENUS}
{.$DEFINE LANG_ESES}
{.$DEFINE LANG_PTBR}

(* End of Language directives definition *)
(******************************************************************************)

(*  Compiler Directives for IDE Version *)

{$IFNDEF FPC}
  {$IFDEF CLR}
    {$DEFINE DELPHINET}
  {$ENDIF}
  
  {$IF Defined(VER370) or (CompilerVersion >= 37)}
    {$DEFINE DELPHI13UP}
    {$DEFINE DELPHI12UP}
    {$DEFINE DELPHI11UP}
    {$DEFINE DELPHI10_4UP}
    {$DEFINE DELPHI10_3UP}
    {$DEFINE DELPHI10_2UP}
    {$DEFINE DELPHI10_1UP}
    {$DEFINE DELPHI10_0UP}
    {$DEFINE DELPHIXE8UP}
    {$DEFINE DELPHIXE7UP}
    {$DEFINE DELPHIXE6UP}
    {$DEFINE DELPHIXE5UP}
    {$DEFINE DELPHIXE4UP}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER370}  

  {$IF Defined(VER360) or (CompilerVersion >= 36)}
    {$DEFINE DELPHI12UP}
    {$DEFINE DELPHI11UP}
    {$DEFINE DELPHI10_4UP}
    {$DEFINE DELPHI10_3UP}
    {$DEFINE DELPHI10_2UP}
    {$DEFINE DELPHI10_1UP}
    {$DEFINE DELPHI10_0UP}
    {$DEFINE DELPHIXE8UP}
    {$DEFINE DELPHIXE7UP}
    {$DEFINE DELPHIXE6UP}
    {$DEFINE DELPHIXE5UP}
    {$DEFINE DELPHIXE4UP}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER360}

  {$IF Defined(VER350) or (CompilerVersion >= 35)}
    {$DEFINE DELPHI11UP}
    {$DEFINE DELPHI10_4UP}
    {$DEFINE DELPHI10_3UP}
    {$DEFINE DELPHI10_2UP}
    {$DEFINE DELPHI10_1UP}
    {$DEFINE DELPHI10_0UP}
    {$DEFINE DELPHIXE8UP}
    {$DEFINE DELPHIXE7UP}
    {$DEFINE DELPHIXE6UP}
    {$DEFINE DELPHIXE5UP}
    {$DEFINE DELPHIXE4UP}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER350}

  {$IF Defined(VER340) or (CompilerVersion >= 34)}
    {$DEFINE DELPHI10_4UP}
    {$DEFINE DELPHI10_3UP}
    {$DEFINE DELPHI10_2UP}
    {$DEFINE DELPHI10_1UP}
    {$DEFINE DELPHI10_0UP}
    {$DEFINE DELPHIXE8UP}
    {$DEFINE DELPHIXE7UP}
    {$DEFINE DELPHIXE6UP}
    {$DEFINE DELPHIXE5UP}
    {$DEFINE DELPHIXE4UP}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER340}

  {$IF Defined(VER330) or (CompilerVersion >= 33)}
    {$DEFINE DELPHI10_3UP}
    {$DEFINE DELPHI10_2UP}
    {$DEFINE DELPHI10_1UP}
    {$DEFINE DELPHI10_0UP}
    {$DEFINE DELPHIXE8UP}
    {$DEFINE DELPHIXE7UP}
    {$DEFINE DELPHIXE6UP}
    {$DEFINE DELPHIXE5UP}
    {$DEFINE DELPHIXE4UP}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER330}

  {$IF Defined(VER320) or (CompilerVersion >= 32)}
    {$DEFINE DELPHI10_2UP}
    {$DEFINE DELPHI10_1UP}
    {$DEFINE DELPHI10_0UP}
    {$DEFINE DELPHIXE8UP}
    {$DEFINE DELPHIXE7UP}
    {$DEFINE DELPHIXE6UP}
    {$DEFINE DELPHIXE5UP}
    {$DEFINE DELPHIXE4UP}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER320}

  {$IF Defined(VER310) or (CompilerVersion >= 31)}
    {$DEFINE DELPHI10_1UP}
    {$DEFINE DELPHI10_0UP}
    {$DEFINE DELPHIXE8UP}
    {$DEFINE DELPHIXE7UP}
    {$DEFINE DELPHIXE6UP}
    {$DEFINE DELPHIXE5UP}
    {$DEFINE DELPHIXE4UP}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER310}

  {$IF Defined(VER300) or (CompilerVersion >= 30)}
    {$DEFINE DELPHI10_0UP}
    {$DEFINE DELPHIXE8UP}
    {$DEFINE DELPHIXE7UP}
    {$DEFINE DELPHIXE6UP}
    {$DEFINE DELPHIXE5UP}
    {$DEFINE DELPHIXE4UP}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER300}

  {$IF Defined(VER290) or (CompilerVersion >= 29)}
    {$DEFINE DELPHIXE8UP}
    {$DEFINE DELPHIXE7UP}
    {$DEFINE DELPHIXE6UP}
    {$DEFINE DELPHIXE5UP}
    {$DEFINE DELPHIXE4UP}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER290}

  {$IF Defined(VER280) or (CompilerVersion >= 28)}
    {$DEFINE DELPHIXE7UP}
    {$DEFINE DELPHIXE6UP}
    {$DEFINE DELPHIXE5UP}
    {$DEFINE DELPHIXE4UP}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER280}

  {$IF Defined(VER270) or (CompilerVersion >= 27)}
    {$DEFINE DELPHIXE6UP}
    {$DEFINE DELPHIXE5UP}
    {$DEFINE DELPHIXE4UP}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER270}

  {$IF Defined(VER260) or (CompilerVersion >= 26)}
    {$DEFINE DELPHIXE5UP}
    {$DEFINE DELPHIXE4UP}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER260}

  {$IF Defined(VER250) or (CompilerVersion >= 25)}
    {$DEFINE DELPHIXE4UP}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER250}

  {$IF Defined(VER240) or (CompilerVersion >= 24)}
    {$DEFINE DELPHIXE3UP}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER240}

  {$IF Defined(VER230) or (CompilerVersion >= 23)}
    {$DEFINE DELPHIXE2UP}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER230}

  {$IF Defined(VER220) or (CompilerVersion >= 22)}
    {$DEFINE DELPHIXEUP}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER220}

  {$IF Defined(VER210) or (CompilerVersion >= 21)}
    {$DEFINE DELPHI2010UP}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER210}

  {$IF Defined(VER200) or (CompilerVersion >= 20)}
    {$DEFINE DELPHI2009UP}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER200}

  {$IF Defined(VER190) or (CompilerVersion >= 19)}
    {$DEFINE DELPHI2007UP}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER190}

  {$IF Defined(VER180) or Defined(VER185) or (CompilerVersion >= 18)}
    {$DEFINE DELPHI2006UP}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER180 OR VER185}

  {$IF Defined(VER170) or (CompilerVersion >= 17)}
    {$DEFINE DELPHI2005UP}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER170}

  {$IF Defined(VER160) or (CompilerVersion >= 16)}
    {$DEFINE DELPHI8UP}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER160}

  {$IF Defined(VER150) or (CompilerVersion >= 15)}
    {$DEFINE DELPHI7UP}
  {$IFEND ~VER150}
{$ENDIF}

{$IF Defined(FPC) or Defined(DELPHIXE7UP)}
  {$DEFINE NewDelphiAndLazarus}
{$IFEND}
{$IF Defined(FPC) or (Not Defined(DELPHIXE7UP) AND Defined(DelphiXEUP))}
  {$DEFINE OldDelphiAndLazarus}
{$IFEND}
{$IF Defined(FPC) or Not Defined(DelphiXEUP)}
  {$DEFINE DeprecatedDelphiAndLazarus}
{$IFEND}

(* End of Compiler Directives for IDE Version *)
(******************************************************************************)
(* FRAMEWORK Directives *)

{$IFNDEF FPC}
  {$IFDEF DELPHIXE3UP}
    {$IF Declared(FireMonkeyVersion) or Defined(FRAMEWORK_FMX) or Defined(LINUX64)}
      {$DEFINE HAS_FMX}
    {$IFEND}
  {$ENDIF}
{$ENDIF}

(* End of FRAMEWORK Directives *)
(******************************************************************************)
(*  OS Architecture Directives *)

{$IF Defined(IOS) or Defined(IOS64) or Defined(DCCIOS32) or Defined(MACOS) or
     Defined(MACOS32) or Defined(DARWIN)}
  {$IFDEF FPC}
    {$DEFINE RALAppleFPC}
  {$ELSE}
    {$DEFINE RALApple}
    {$DEFINE HAS_UTF8}
    {$DEFINE HAS_FMX}
  {$ENDIF}
{$IFEND}

{$IF Defined(ANDROID) or Defined(Android64) or Defined(Android32)}
  {$IFDEF FPC}
    {$DEFINE RALAndroidFPC}
  {$ELSE}
    {$DEFINE RALAndroid}
    {$DEFINE HAS_UTF8}
    {$DEFINE HAS_FMX}
  {$ENDIF}
{$IFEND}

{$IF Defined(LINUX) or Defined(LINUX32) or Defined(LINUX64) or Defined(UNIX)}
  {$IFDEF FPC}
    {$DEFINE RALLinuxFPC}
  {$ELSE}
    {$DEFINE RALLinux}
    {$DEFINE HAS_UTF8}
    {$IFDEF HAS_FMX}
      {$DEFINE RALLinuxFMX}
    {$ENDIF}
  {$ENDIF}
{$IFEND}

{$IF Defined(POSIX)}
  {$DEFINE RALPosix}
{$IFEND}

{$IF Defined(NEXTGEN)}
  {$DEFINE RALNextGen}
{$IFEND}

{$IF (Defined(IOS) or Defined(ANDROID)) AND Defined(HAS_FMX)}
  {$DEFINE RALFMXMobile}
{$IFEND}

{$IF (Defined(MSWindows)) or Defined(WINDOWS)}
  {$DEFINE RALWindows}
{$IFEND}

(* End of OS Architecture Directives *)
(******************************************************************************)
(* GUI Directives *)

{$IF Defined(CONSOLE) or Defined(FRAMEWORK) or Defined(LCL) or Defined(LAMW)}
  {$DEFINE NOGUI}
{$IFEND}

(* End of GUI Directives *)
(* Delphi workaround Directives *)

{$IFDEF DELPHIXE8UP}
  {$DEFINE NOTRAWSUPPORT}
{$ENDIF}

(* End of Delphi workaround Directives *)
(******************************************************************************)
(* General functional Directives *)

{$IF Defined(FPC) OR Defined(DELPHIXEUP)}
  {$DEFINE HAS_Encoding}
{$IFEND}

{$IFDEF DELPHI2010UP}
  {$DEFINE SUPPORTS_UNICODE_STRING}
  {$POINTERMATH ON}
{$ENDIF}

(* End of General functional Directives *)
(******************************************************************************)
(* Capability symbols: what the language and RTL of this compiler offer. Optional
   sugar (anonymous handlers, attribute controllers, extended-RTTI serialisation,
   interface proxies) lives in units whose whole content sits under one of these, so
   the unit compiles empty where the feature is missing. By the probes of the
   capabilities tool: Delphi XE2, 10, 10.4 and 13 have all of
   them (TVirtualInterface needs XE2); FPC 3.2.x has generics only; FPC 3.3.1 adds
   anonymous methods and attributes (each unit turns on its modeswitch), while its
   extended RTTI still fails at run time and TVirtualInterface needs the ffi invoke
   manager off Windows. *)

{$DEFINE RALHasGenerics}
{$IFDEF FPC}
  // TThread.TerminatedSet: FPC 3.2.2 on
  {$IF Defined(VER2) or Defined(VER3_0) or Defined(VER3_2_0)}
  {$ELSE}
    {$DEFINE RALHasThreadTerminatedSet}
  {$IFEND}
  { sslsockets' OnVerifyCertificate can refuse (var Allow) and the OpenSSL handler
    shows its TSSL: FPC 3.2.2 on }
  {$IF Defined(VER2) or Defined(VER3_0) or Defined(VER3_2_0)}
  {$ELSE}
    {$DEFINE RALHasFPCertVerify}
  {$IFEND}
  // FPC 3.3.1 on (VERx_y, not FPC_FULLVERSION: Delphi XE2 parses an if directive
  // even in skipped blocks)
  {$IF Defined(VER2) or Defined(VER3_0) or Defined(VER3_2)}
  {$ELSE}
    {$DEFINE RALHasAnonMethods}
    {$DEFINE RALHasAttributes}
  {$IFEND}
{$ELSE}
  {$IFDEF DELPHI2010UP}
    {$DEFINE RALHasAnonMethods}
    {$DEFINE RALHasAttributes}
    {$DEFINE RALHasExtRTTI}
  {$ENDIF}
  {$IFDEF DELPHIXE2UP}
    {$DEFINE RALHasVirtualInterface}
  {$ENDIF}
{$ENDIF}

(* End of Capability symbols *)
(******************************************************************************)
(* CPU Architecture Directives *)

{$IFDEF FPC}
  {$DEFINE CPUASM} // FPC defines CPU32, CPU64 and Unix automatically
{$ELSE}
  {$IF Defined(CPUX64) or Defined(CPU64BITS) or Defined(CPUARM64)}
    {$DEFINE CPU64}
    {$DEFINE CPUASM}
    {$DEFINE DELPHI64_TEMPORARY}
  {$ELSE}
    {$DEFINE CPU386} // For Borland compilers select the x86 compat assembler by default
    {$DEFINE CPU32}  // Assume Borland compilers are 32-bit (rather than 64-bit)
    {$DEFINE CPUASM}
  {$IFEND}
{$ENDIF}

{ Inline x86 assembler: RALAsmX86 and RALAsmX64 where the compiler takes it
  (FPC i386 and x86_64, Delphi Win32 and Win64), never on Delphi's LLVM
  compilers (Linux64, Android, iOS, macOS), which take none }
{$IFDEF FPC}
  {$IFDEF CPUI386}
    {$DEFINE RALAsmX86}
  {$ENDIF}
  {$IFDEF CPUX86_64}
    {$DEFINE RALAsmX64}
  {$ENDIF}
{$ELSE}
  {$IFDEF MSWINDOWS}
    {$IFDEF CPUX64}
      {$DEFINE RALAsmX64}
    {$ELSE}
      {$DEFINE RALAsmX86}
    {$ENDIF}
  {$ENDIF}
{$ENDIF}

(* End of CPU Architecture Directives *)
(******************************************************************************)
(* Lazarus/FPC exclusive Directives *)

{$IFDEF FPC}
  {$IFDEF VER1_0}
     Please use FPC 2.0 or higher to compile this.
  {$ELSE}
    {$DEFINE SUPPORTS_OUTPARAMS}
    {$DEFINE SUPPORTS_WIDECHAR}
    {$DEFINE SUPPORTS_WIDESTRING}
    {$IFDEF HASINTF}
      {$DEFINE SUPPORTS_INTERFACE}
    {$ENDIF}
    {$IFDEF HASVARIANT}
      {$DEFINE SUPPORTS_VARIANT}
    {$ENDIF}
    {$IFDEF FPC_HAS_TYPE_SINGLE}
      {$DEFINE SUPPORTS_SINGLE}
    {$ENDIF}
    {$IFDEF FPC_HAS_TYPE_DOUBLE}
      {$DEFINE SUPPORTS_DOUBLE}
    {$ENDIF}
    {$IFDEF FPC_HAS_TYPE_EXTENDED}
      {$DEFINE SUPPORTS_EXTENDED}
    {$ENDIF}
    {$IFDEF HASCURRENCY}
      {$DEFINE SUPPORTS_CURRENCY}
    {$ENDIF}
    {$DEFINE SUPPORTS_THREADVAR}
    {$DEFINE SUPPORTS_CONSTPARAMS}
    {$DEFINE SUPPORTS_LONGWORD}
    {$DEFINE SUPPORTS_INT64}
    {$DEFINE SUPPORTS_DYNAMICARRAYS}
    {$DEFINE SUPPORTS_DEFAULTPARAMS}
    {$DEFINE SUPPORTS_OVERLOAD}
    {$DEFINE ACCEPT_DEPRECATED}  // 2.2 also gives warnings
    {$DEFINE ACCEPT_PLATFORM}    // 2.2 also gives warnings
    {$DEFINE ACCEPT_LIBRARY}
    {$DEFINE SUPPORTS_EXTSYM}
    {$DEFINE SUPPORTS_NODEFINE}
    {$DEFINE SUPPORTS_CUSTOMVARIANTS}
    {$DEFINE SUPPORTS_VARARGS}
    {$DEFINE SUPPORTS_ENUMVALUE}
    {$IFDEF LINUX}
      {$DEFINE HAS_UNIT_LIBC}
    {$ENDIF LINUX}
    {$DEFINE HAS_UNIT_CONTNRS}
    {$DEFINE HAS_UNIT_TYPES}
    {$DEFINE HAS_UNIT_VARIANTS}
    {$DEFINE HAS_UNIT_STRUTILS}
    {$DEFINE HAS_UNIT_DATEUTILS}
    {$DEFINE HAS_UNIT_RTLCONSTS}
    {$DEFINE XPLATFORM_RTL}

    {$IFDEF VER2_2}
      {$DEFINE SUPPORTS_DISPINTERFACE}
      {$DEFINE SUPPORTS_IMPLEMENTS}
      {$DEFINE SUPPORTS_DISPID}
    {$ELSE}
      {$UNDEF SUPPORTS_DISPINTERFACE}
      {$UNDEF SUPPORTS_IMPLEMENTS}
    {$endif}
    {$UNDEF SUPPORTS_UNSAFE_WARNINGS}
  {$ENDIF}
{$ENDIF FPC}

(* End of Lazarus/FPC exclusive Directives *)
(******************************************************************************)
(* Compiler switches in effect, as defines *)

{$IFOPT A+} {$DEFINE ALIGN_ON} {$ENDIF}
{$IFOPT B+} {$DEFINE BOOLEVAL_ON} {$ENDIF}
{$IFDEF COMPILER2_UP}
  {$IFOPT C+} {$DEFINE ASSERTIONS_ON} {$ENDIF}
{$ENDIF}
{$IFOPT D+} {$DEFINE DEBUGINFO_ON} {$ENDIF}
{$IFOPT G+} {$DEFINE IMPORTEDDATA_ON} {$ENDIF}
{$IFDEF COMPILER2_UP}
  {$IFOPT H+} {$DEFINE LONGSTRINGS_ON} {$ENDIF}
{$ENDIF}

{$IFOPT I+} {$DEFINE IOCHECKS_ON} {$ENDIF}
{$IFDEF COMPILER2_UP}
  {$IFOPT J+} {$DEFINE WRITEABLECONST_ON} {$ENDIF}
{$ENDIF}
{$IFOPT L+} {$DEFINE LOCALSYMBOLS} {$DEFINE LOCALSYMBOLS_ON} {$ENDIF}
{$IFOPT M+} {$DEFINE TYPEINFO_ON} {$ENDIF}
{$IFOPT O+} {$DEFINE OPTIMIZATION_ON} {$ENDIF}
{$IFOPT P+} {$DEFINE OPENSTRINGS_ON} {$ENDIF}
{$IFOPT Q+} {$DEFINE OVERFLOWCHECKS_ON} {$ENDIF}
{$IFOPT R+} {$DEFINE RANGECHECKS_ON} {$ENDIF}

{$IFOPT T+} {$DEFINE TYPEDADDRESS_ON} {$ENDIF}
{$IFOPT U+} {$DEFINE SAFEDIVIDE_ON} {$ENDIF}
{$IFOPT V+} {$DEFINE VARSTRINGCHECKS_ON} {$ENDIF}
{$IFOPT W+} {$DEFINE STACKFRAMES_ON} {$ENDIF}

{$IFOPT X+} {$DEFINE EXTENDEDSYNTAX_ON} {$ENDIF}

// for Delphi/BCB trial versions remove the point from the line below
{.$UNDEF SUPPORTS_WEAKPACKAGEUNIT}

(* Up to Delphi 10.1 the compiler loses track of a value set inside try..finally
   or before an Exit, and warns that it might be undefined; 10.2 and later check
   the same code right, and keep the two warnings on *)
{$IFNDEF FPC}
  {$IFNDEF DELPHI10_2UP}
    {$WARN NO_RETVAL OFF}
    {$WARN USE_BEFORE_DEF OFF}
  {$ENDIF}
{$ENDIF}

(* End of Compiler settings *)
(******************************************************************************)

