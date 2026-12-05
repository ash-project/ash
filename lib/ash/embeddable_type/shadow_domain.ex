defmodule Ash.EmbeddableType.ShadowDomain do
  @moduledoc false
  use Ash.Domain, validate_config_inclusion?: false

  resources do
    allow_unregistered?(true)
  end

  execution do
    timeout(:infinity)
  end
end
