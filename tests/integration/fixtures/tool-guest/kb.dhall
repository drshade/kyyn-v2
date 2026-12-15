{ outputs = [] : List { name : Text, description : Text, query : Text, sink : { plugin : Text, instanceName : Text, method : Text } }, model = None { provider : < OpenAI | Anthropic >, model : Text, credential : Text }, views = [] : List { name : Text, description : Text, path : Text }, attributes = [ "Main.items" ]
, schemaMetadata = "Annotations.metadata"
, validator = "Validate.validate"
, queries =
  [ { name = "total", description = "Sum exact amounts"
    , implementation = "Queries.total"
    , inputType = "Queries.Args", inputMetadata = "Annotations.emptyMetadata"
    , resultType = "Queries.Total", resultMetadata = "Annotations.emptyMetadata"
    }
  ]
, tools = [ { name = "count", description = "Count through the captured method", implementation = "Tools.count", inputType = "Tools.Args", resultType = "Tools.Result" }
  , { name = "listCount", description = "Count through generic evidence", implementation = "Tools.listCount", inputType = "Tools.Args", resultType = "Tools.Result" }
  ]
}
