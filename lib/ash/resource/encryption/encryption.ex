# SPDX-FileCopyrightText: 2026 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Resource.Encryption do
  @on_decrypt_type {:spark_function_behaviour, Ash.Resource.Encryption.OnDecrypt,
                    {Ash.Resource.Encryption.OnDecrypt.Function, 3}}

  @attribute %Spark.Dsl.Entity{
    name: :attribute,
    describe: "Configures an attribute of type `Ash.Type.Encrypted`.",
    target: Ash.Resource.Encryption.Attribute,
    args: [:name],
    schema: [
      name: [
        type: :atom,
        required: true,
        doc: "The name of the attribute."
      ],
      on_decrypt: [
        type: @on_decrypt_type,
        doc: """
        A callback that runs before the values of this attribute are decrypted.
        Replaces the `on_decrypt` of the section. See `Ash.Resource.Encryption.OnDecrypt`.
        """
      ]
    ]
  }

  @encryption %Spark.Dsl.Section{
    name: :encryption,
    describe: "Configures how encrypted attributes are decrypted.",
    entities: [@attribute],
    schema: [
      on_decrypt: [
        type: @on_decrypt_type,
        doc: """
        A callback that runs before the values of each attribute in this section
        are decrypted. See `Ash.Resource.Encryption.OnDecrypt`.
        """
      ]
    ]
  }

  @moduledoc """
  Controls when `Ash.Type.Encrypted` attributes are decrypted, and runs a
  callback before Ash decrypts them.

  ```elixir
  use Ash.Resource,
    extensions: [Ash.Resource.Encryption]

  attributes do
    attribute :ssn, :encrypted do
      constraints keys: {MyApp.Keys, :encryption_keys, []}
      public? true
      sensitive? true
    end
  end

  encryption do
    on_decrypt MyApp.AuditDecryption

    attribute :ssn
  end
  ```

  Ash also decrypts the values that calculations load, and calls the callback
  for them.

  Embedded resources cannot use this extension.
  """

  @doc false
  def encrypted_type?(type),
    do: Ash.Type.NewType.subtype_of(Ash.Type.get_type(type)) == Ash.Type.Encrypted

  use Spark.Dsl.Extension,
    sections: [@encryption],
    transformers: [Ash.Resource.Encryption.Transformers.SetUpEncryption],
    verifiers: [Ash.Resource.Encryption.Verifiers.VerifyEncryption]
end
