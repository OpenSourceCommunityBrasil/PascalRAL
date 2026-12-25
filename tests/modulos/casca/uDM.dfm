object DM: TDM
  Height = 150
  Width = 215
  object ev: TRALRESTDWServerEvents
    Events = <
      item
        Name = 'ola'
        EventName = 'ola'
        Params = <
          item
            ParamName = 'a'
          end>
        OnAuthRequest = OlaAuth
        OnReplyEvent = OlaReplyEvent
      end>
  end
end
