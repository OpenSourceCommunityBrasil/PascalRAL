object F: TF
  OnCreate = FormCreate
  object Srv: TRALIndyServer
    CORSOptions.AllowOrigin = '*'
    CORSOptions.MaxAge = 600
    Port = 8000
  end
  object Dbm: TRALDBModule
    Server = Srv
    Domain = '/db'
  end
  object Rdw: TRALRESTDWModule
    Server = Srv
    Domain = '/api'
    ClassModule = 'TDM'
  end
end
