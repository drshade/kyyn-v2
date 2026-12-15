{ outputs = [] : List { name : Text, description : Text, query : Text, sink : { plugin : Text, instanceName : Text, method : Text } }, views = [] : List { name : Text, description : Text, path : Text }, attributes = [ "Main.items" ]
, schemaMetadata = "Annotations.metadata"
, validator = "Validate.validate"
, queries =
  [ { name = "total", description = "Sum exact amounts"
    , implementation = "Queries.total"
    , inputType = "Queries.Args", inputMetadata = "Annotations.emptyMetadata"
    , resultType = "Queries.Total", resultMetadata = "Annotations.emptyMetadata"
    }
  ]
, tools = [{ name = "draft", description = "Nested recorded model turns", implementation = "Tools.draft", inputType = "Tools.Input", resultType = "Tools.Output" }, { name = "assess", description = "Applicative recorded judgement", implementation = "Tools.assess", inputType = "Tools.Input", resultType = "Tools.Input" }]
, model = Some { provider = < OpenAI | Anthropic >.Anthropic, model = "fixture-model", credential = "MODEL_KEY" }
}
