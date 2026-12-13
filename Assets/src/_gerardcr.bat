@echo off
set path_brcc32="D:\IDE\Embarcadero\Studio\7\Bin\brcc32.exe"
if NOT EXIST %path_brcc32% (
  echo "Segundo Path brcc32"
  set path_brcc32="C:\Program Files (x86)\Embarcadero\Studio\20.0\bin\brcc32.exe" 
) 

echo PascalRALDsgn
%path_brcc32% -fo "..\..\pkg\Delphi\D130\PascalRALDsgn.dcr" "PascalRAL.rc"
echo RALPluginAuth
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Plugins\RALPluginAuthPackage.dcr" "RALPluginAuth.rc"
echo RALPluginTLS
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Plugins\RALPluginTLSPackage.dcr" "RALPluginTLS.rc"
echo RALPluginSSL
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Plugins\RALPluginSSLPackage.dcr" "RALPluginSSL.rc"
echo RALPluginObservability
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Plugins\RALPluginObservabilityPackage.dcr" "RALPluginObservability.rc"
echo RALPluginTraffic
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Plugins\RALPluginTrafficPackage.dcr" "RALPluginTraffic.rc"
echo RALPluginFeatureFlags
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Plugins\RALPluginFeatureFlagsPackage.dcr" "RALPluginFeatureFlags.rc"
echo RALPluginCache
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Plugins\RALPluginCachePackage.dcr" "RALPluginCache.rc"
echo RALPluginForwarded
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Plugins\RALPluginForwardedPackage.dcr" "RALPluginForwarded.rc"
echo RALModuleMCPDB
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleMCPDBPackage.dcr" "RALModuleMCPDB.rc"
echo RALModuleMCP
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleMCPPackage.dcr" "RALModuleMCP.rc"
echo RALModuleJSONRPC
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleJSONRPCPackage.dcr" "RALModuleJSONRPC.rc"
echo RALModuleGrpc
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleGrpcPackage.dcr" "RALModuleGrpc.rc"
echo RALModuleWebSocket
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleWebSocketPackage.dcr" "RALModuleWebSocket.rc"
echo RALModuleWebSocketMQTT
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleWebSocketMQTTPackage.dcr" "RALModuleWebSocketMQTT.rc"
echo RALModuleSignalR
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleSignalRPackage.dcr" "RALModuleSignalR.rc"
echo RALModuleGraphQL
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleGraphQLPackage.dcr" "RALModuleGraphQL.rc"
echo RALModuleGraphQLDB
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleGraphQLDBPackage.dcr" "RALModuleGraphQLDB.rc"
echo RALClientLiveBindings
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Client\RALClientLiveBindingsPackage.dcr" "RALClientLiveBindings.rc"
echo RALModuleProxy
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleProxyDsgn.dcr" "RALModuleProxy.rc"
echo RALStorage
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Storage\RALStoragePackage.dcr" "RALStorage.rc"
echo RALStorageBSON
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Storage\RALStorageBSONPackage.dcr" "RALStorageBSON.rc"
echo RALDB
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Database\RALDBDsgn.dcr" "RALDB.rc"
echo RALDBFireDAC
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Database\RALDBFireDACDsgn.dcr" "RALDBFireDAC.rc"
echo RALDBFireDACDAO
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Database\RALDBFireDACDAOPackage.dcr" "RALDBFireDACDAO.rc"
echo RALDBZeos
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Database\RALDBZeosDsgn.dcr" "RALDBZeos.rc"
echo RALModuleWeb
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleWebPackage.dcr" "RALModuleWeb.rc"
echo RALModuleSwagger
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleSwaggerPackage.dcr" "RALModuleSwagger.rc"
echo RALModuleACME
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleACMEPackage.dcr" "RALModuleACME.rc"
echo RALModuleXML
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleXMLPackage.dcr" "RALModuleXML.rc"
echo RALModuleMQTT
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleMQTTDsgn.dcr" "RALModuleMQTT.rc"
echo RALModuleMail
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleMailDsgn.dcr" "RALModuleMail.rc"
echo RALModuleChat
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleChatDsgn.dcr" "RALModuleChat.rc"
echo RALModuleChatTelegram
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleChatTelegramDsgn.dcr" "RALModuleChatTelegram.rc"
echo RALModuleChatDiscord
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleChatDiscordDsgn.dcr" "RALModuleChatDiscord.rc"
echo RALModuleChatSlack
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleChatSlackDsgn.dcr" "RALModuleChatSlack.rc"
echo RALModuleChatTeams
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleChatTeamsDsgn.dcr" "RALModuleChatTeams.rc"
echo RALModuleChatMeta
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleChatMetaDsgn.dcr" "RALModuleChatMeta.rc"
echo RALModuleChatWhatsAppWeb
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleChatWhatsAppWebDsgn.dcr" "RALModuleChatWhatsAppWeb.rc"
echo RALModuleChatDB
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleChatDBPackage.dcr" "RALModuleChatDB.rc"
echo RALModuleMQTTDB
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleMQTTDBDsgn.dcr" "RALModuleMQTTDB.rc"
echo RALModuleSOAP
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleSOAPDsgn.dcr" "RALModuleSOAP.rc"
echo NetHttp
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Engine\NetHttpRAL.dcr" "NetHttp.rc"
echo Indy
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Engine\IndyRAL.dcr" "Indy.rc"
echo Synopse
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Engine\SynopseRAL.dcr" "Synopse.rc"
echo UniGUIRALDsgn
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Engine\UniGUIRALDsgn.dcr" "UniGUI.rc"
echo Sagui
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Engine\SaguiRAL.dcr" "Sagui.rc"
echo MsQuic
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Engine\MsQuicRAL.dcr" "MsQuic.rc"
echo RALCryptoPassword
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Crypto\RALCryptoPasswordPackage.dcr" "RALCryptoPassword.rc"
echo RALModuleObjects
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleObjectsPackage.dcr" "RALModuleObjects.rc"
echo RALModuleControllers
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleControllersPackage.dcr" "RALModuleControllers.rc"
echo FastCGI
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Engine\FastCGIRAL.dcr" "FastCGI.rc"
echo SCGI
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Engine\SCGIRAL.dcr" "SCGI.rc"
echo Uwsgi
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Engine\UwsgiRAL.dcr" "Uwsgi.rc"
echo XSocket
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Engine\XSocketRAL.dcr" "XSocket.rc"
echo NgHttp2
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Engine\NgHttp2RAL.dcr" "NgHttp2.rc"
echo InProc
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Engine\InProcRAL.dcr" "InProc.rc"
echo WebBroker
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Engine\WebBrokerRAL.dcr" "WebBroker.rc"
echo RALHosting
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Hosting\RALHostingPackage.dcr" "RALHosting.rc"
echo RALHostingJobQueue
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Hosting\RALHostingJobQueuePackage.dcr" "RALHostingJobQueue.rc"
echo RALHostingJobQueueDB
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Hosting\RALHostingJobQueueDBPackage.dcr" "RALHostingJobQueueDB.rc"
echo RALHostingContainer
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Hosting\RALHostingContainerPackage.dcr" "RALHostingContainer.rc"
echo RALHostingTask
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Hosting\RALHostingTaskPackage.dcr" "RALHostingTask.rc"
echo RALModuleEventBus
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleEventBusPackage.dcr" "RALModuleEventBus.rc"
echo RALModuleEventBusMQTT
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleEventBusMQTTPackage.dcr" "RALModuleEventBusMQTT.rc"
echo RALModuleStateful
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleStatefulPackage.dcr" "RALModuleStateful.rc"
echo RALModuleHypermedia
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleHypermediaPackage.dcr" "RALModuleHypermedia.rc"
echo RALStoreRedis
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Store\RALStoreRedisPackage.dcr" "RALStoreRedis.rc"
echo RALModuleWebSocketRedis
%path_brcc32% -fo "..\..\pkg\Delphi\D130\Modules\RALModuleWebSocketRedisPackage.dcr" "RALModuleWebSocketRedis.rc"
