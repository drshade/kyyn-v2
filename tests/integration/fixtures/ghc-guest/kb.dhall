{ outputs = [] : List { name : Text, description : Text, query : Text, sink : { plugin : Text, instanceName : Text, method : Text } }, model = None { provider : < OpenAI | Anthropic >, model : Text, credential : Text }, views = [] : List { name : Text, description : Text, path : Text }, attributes = [ "Main.items" ]
, schemaMetadata = "Annotations.metadata"
, validator = "Validate.validate"
, projections = [ { name = "inventory", implementation = "Queries.inventory" } ]
, queries =
  [ { name = "total", description = "Sum exact amounts"
    , implementation = "Queries.total"
    , inputType = "Queries.Args", inputMetadata = "Annotations.emptyMetadata"
    , resultType = "Queries.Total", resultMetadata = "Annotations.emptyMetadata"
    }
  ]
, tools = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text }
}
