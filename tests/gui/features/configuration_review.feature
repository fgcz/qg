Feature: Inspect and correct configuration drafts
  Scenario: Open a malformed TOML section from the validation summary
    Given I entered an incomplete TOML heading
    When I validate and select the reported issue
    Then the editor takes me to its line and column
    And I can undo the change after switching tabs

  Scenario: Validate a new queue pattern before saving
    Given I added a valid queue pattern
    When I validate the draft
    Then the new combinations appear immediately in All Combinations
    And the overview uses the same validated configuration

  Scenario: Recover a deleted row
    Given I delete a sample configuration row
    When I choose Undo delete
    Then the same row is restored
