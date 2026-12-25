object C: TC
  object Cli: TRALClient
  end
  object Con: TRALDBConnection
    Client = Cli
  end
  object Ce: TRALRESTDWClientEvents
    RALClient = Cli
    ModuleRoute = '/api'
  end
  object QMae: TRALRESTDWClientSQL
    DataBase = Con
    SortFields = 'nome'
    SortOrder = soDesc
    MasterCascadeDelete = True
    OnGetDataError = Erro
  end
  object QFilha: TRALRESTDWClientSQL
    DataBase = Con
    CacheUpdateRecords = False
    MasterDataSet = QMae
    MasterFields = 'id'
  end
end
