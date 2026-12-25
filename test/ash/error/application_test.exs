# SPDX-FileCopyrightText: 2019 ash contributors <https://github.com/ash-project/ash/graphs/contributors>
#
# SPDX-License-Identifier: MIT

defmodule Ash.Test.Error.ApplicationTest do
  @moduledoc """
  Tests for `Ash.Error.Application` — the Splode error class for application and
  integration failures (see ash-project/ash#1071).

  These failures are expected outcomes of depending on external systems: service
  outages, rate limits, and similar cases where retrying later may succeed. They
  are not authorization (`forbidden`), request validation (`invalid`), Ash
  misuse (`framework`), or unclassified exceptions (`unknown`).
  """

  use ExUnit.Case, async: true

  alias Ash.Test.Domain, as: Domain

  # Mirrors app-defined integration errors (`use Splode.Error, class: :application`).
  defmodule IntegrationFailureError do
    use Splode.Error,
      fields: [:service, :reason, :retryable?, :retry_after],
      class: :application

    def message(%{service: service, reason: reason, retryable?: retryable?, retry_after: retry_after}) do
      base = "Integration failure#{service_fragment(service)}#{reason_fragment(reason)}"

      cond do
        retryable? && retry_after ->
          base <> " — retry after #{retry_after}s"

        retryable? ->
          base <> " — retryable"

        true ->
          base
      end
    end

    defp service_fragment(nil), do: ""
    defp service_fragment(service), do: " (#{service})"

    defp reason_fragment(nil), do: ""
    defp reason_fragment(reason), do: ": #{reason}"
  end

  defmodule IntegrationResource do
    @moduledoc false
    use Ash.Resource, domain: Domain, data_layer: Ash.DataLayer.Ets

    actions do
      default_accept :*
      defaults [:read, :destroy]

      create :create do
        accept []
      end

      create :create_with_integration_failure do
        accept []

        change fn changeset, _ ->
          Ash.Changeset.add_error(
            changeset,
            IntegrationFailureError.exception(
              service: "PaymentsAPI",
              reason: "upstream returned 503",
              retryable?: true,
              retry_after: 30
            )
          )
        end
      end

      create :create_with_bare_string_error do
        accept []

        change fn changeset, _ ->
          Ash.Changeset.add_error(changeset, "external system unavailable")
        end
      end
    end

    attributes do
      uuid_primary_key :id
    end
  end

  describe "Ash.Error.Application class" do
    test "aggregates a single integration failure leaf into Ash.Error.Application" do
      leaf =
        IntegrationFailureError.exception(
          service: "Billing",
          reason: "timeout",
          retryable?: true,
          retry_after: 10
        )

      assert %Ash.Error.Application{class: :application, errors: errors} =
               Ash.Error.to_error_class(leaf)

      assert [%IntegrationFailureError{service: "Billing", reason: "timeout", retry_after: 10}] =
               errors
    end

    test "aggregates multiple integration failure leaves" do
      leaf1 = IntegrationFailureError.exception(service: "A", reason: "down", retryable?: true)
      leaf2 = IntegrationFailureError.exception(service: "B", reason: "rate limited", retryable?: true)

      result = Ash.Error.to_error_class([leaf1, leaf2])

      assert %Ash.Error.Application{} = result
      assert Enum.count(result.errors) == 2
      assert IntegrationFailureError in Enum.map(result.errors, & &1.__struct__)
    end

    test "unwraps integration failures nested inside Ash.Error.Application" do
      leaf = IntegrationFailureError.exception(service: "API", reason: "unavailable", retryable?: true)

      wrapped = Ash.Error.Application.exception(errors: [leaf])

      assert %Ash.Error.Application{errors: errors} = Ash.Error.to_error_class(wrapped)
      assert [%IntegrationFailureError{}] = errors
    end
  end

  describe "class priority in to_error_class/1" do
    test "application beats unknown" do
      unknown = Ash.Error.Unknown.UnknownError.exception(error: "unexpected")
      integration = IntegrationFailureError.exception(service: "API", reason: "down", retryable?: true)

      assert %Ash.Error.Application{} =
               Ash.Error.to_error_class([unknown, integration])
    end

    test "application beats framework" do
      framework =
        Ash.Error.Framework.FlagAssertionFailed.exception(flag: :example, heading: "test")

      integration = IntegrationFailureError.exception(service: "API", reason: "down", retryable?: true)

      assert %Ash.Error.Application{} =
               Ash.Error.to_error_class([framework, integration])
    end

    test "invalid beats application when both are present" do
      invalid =
        Ash.Error.Changes.InvalidAttribute.exception(
          field: :name,
          message: "is invalid"
        )

      integration = IntegrationFailureError.exception(service: "API", reason: "down", retryable?: true)

      assert %Ash.Error.Invalid{} = Ash.Error.to_error_class([integration, invalid])
    end

    test "forbidden beats application when both are present" do
      forbidden = Ash.Error.Forbidden.MustPassStrictCheck.exception([])

      integration = IntegrationFailureError.exception(service: "API", reason: "down", retryable?: true)

      assert %Ash.Error.Forbidden{} =
               Ash.Error.to_error_class([integration, forbidden])
    end
  end

  describe "builtin integration error leaves" do
    test "ServiceUnavailable uses class application and optional metadata" do
      error =
        Ash.Error.Application.ServiceUnavailable.exception(
          service: "WeatherAPI",
          reason: "returned 503",
          retryable?: true,
          retry_after: 60
        )

      assert error.class == :application
      assert Exception.message(error) =~ "WeatherAPI"
      assert Exception.message(error) =~ "503"
      assert Exception.message(error) =~ "60"
    end

    test "RateLimited uses class application and optional retry_after" do
      error =
        Ash.Error.Application.RateLimited.exception(
          service: "SearchAPI",
          retry_after: 120,
          retryable?: true
        )

      assert error.class == :application
      assert Exception.message(error) =~ "SearchAPI"
      assert Exception.message(error) =~ "120"
    end

    test "Error is a generic application integration failure" do
      error =
        Ash.Error.Application.Error.exception(
          message: "dependency unavailable",
          service: "Notifications",
          retryable?: true,
          retry_after: 5
        )

      assert error.class == :application
      assert Exception.message(error) =~ "dependency unavailable"
      assert Exception.message(error) =~ "Notifications"
    end
  end

  describe "error_descriptions/1" do
    test "includes an application section for integration failures" do
      leaf = IntegrationFailureError.exception(service: "API", reason: "down", retryable?: true)

      descriptions = Ash.Error.error_descriptions([leaf])

      assert descriptions =~ "Application"
      assert descriptions =~ "down"
    end

    test "orders application after invalid and before framework in mixed failures" do
      invalid =
        Ash.Error.Changes.InvalidAttribute.exception(field: :email, message: "is invalid")

      integration = IntegrationFailureError.exception(service: "API", reason: "down", retryable?: true)

      framework =
        Ash.Error.Framework.FlagAssertionFailed.exception(flag: :example, heading: "test")

      descriptions = Ash.Error.error_descriptions([framework, integration, invalid])

      invalid_index = :binary.match(descriptions, "Input Invalid") |> elem(0)
      application_index = :binary.match(descriptions, "Application") |> elem(0)
      framework_index = :binary.match(descriptions, "Framework") |> elem(0)

      assert invalid_index < application_index
      assert application_index < framework_index
    end
  end

  describe "changeset and action plumbing" do
    test "create returns Ash.Error.Application for integration failures added in a change" do
      assert {:error, %Ash.Error.Application{errors: errors}} =
               IntegrationResource
               |> Ash.Changeset.for_create(:create_with_integration_failure)
               |> Ash.create()

      assert [%IntegrationFailureError{} | _] = errors
    end

    test "Ash.Test.assert_has_error matches the application error class" do
      result =
        IntegrationResource
        |> Ash.Changeset.for_create(:create_with_integration_failure)
        |> Ash.create()

      assert Ash.Test.assert_has_error(result, Ash.Error.Application, fn error ->
               match?(%IntegrationFailureError{}, error)
             end)
    end
  end

  describe "failures that remain other error classes" do
    test "bare strings added as errors are not classified as application" do
      assert {:error, error} =
               IntegrationResource
               |> Ash.Changeset.for_create(:create_with_bare_string_error)
               |> Ash.create()

      refute match?(%Ash.Error.Application{}, error)
    end

    test "Ash.Error.Invalid.Timeout is still invalid, not application" do
      timeout = Ash.Error.Invalid.Timeout.exception(name: "MyDomain", timeout: 1000)

      assert %Ash.Error.Invalid{} = Ash.Error.to_error_class(timeout)
      refute match?(%Ash.Error.Application{}, Ash.Error.to_error_class(timeout))
    end

    test "Ash.Error.Invalid.Unavailable is still invalid, not application" do
      unavailable =
        Ash.Error.Invalid.Unavailable.exception(
          resource: IntegrationResource,
          source: nil,
          reason: "locked"
        )

      assert %Ash.Error.Invalid{} = Ash.Error.to_error_class(unavailable)
    end
  end
end