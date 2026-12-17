Feature: Preserve a queue draft and make recovery explicit
  Scenario: Editing settings does not reshuffle samples
    Given a randomized queue with a generated seed
    When I edit the sample volume
    Then the sample order and automatic queue name stay the same
    When I choose Reshuffle
    Then the run uses a new seed

  Scenario: Browse saved runs without losing a sample draft
    Given a sample table and edited queue settings
    When I open a saved run and exit replay
    Then I return to the original sample table and queue settings

  Scenario: Recover from a failed sample read
    Given I select an order and the first sample request fails
    Then the app shows Retry loading samples
    When I retry and the request succeeds
    Then the selected order remains checked and the preview is available

  Scenario: Keep selected orders accessible while scrolling
    Given an order table taller than its viewport
    When I scroll through the order table
    Then checked orders stay just below the headers and I can uncheck them
