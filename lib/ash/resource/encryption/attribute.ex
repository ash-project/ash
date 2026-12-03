# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Encryption.Attribute do
  @moduledoc "Represents an encrypted attribute configured in the `encryption` section."

  defstruct [:name, :on_decrypt, __spark_metadata__: nil]

  @type t :: %__MODULE__{
          name: atom(),
          on_decrypt: {module(), Keyword.t()} | nil,
          __spark_metadata__: Spark.Dsl.Entity.spark_meta()
        }
end
