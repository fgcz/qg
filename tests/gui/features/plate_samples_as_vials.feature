Feature: Plate-registered samples can be run as vials
  As a core operator whose user moved plate-registered samples into vials
  I want to run the samples of a plate order as a Vial queue
  So that the queue matches where the samples physically sit.

  # The checkbox lives in the Edit Samples tab and is offered only when the selected
  # source holds injection-plate samples. Fixtures: 37180 plate-only (12 samples),
  # 37182 vial-only.

  Scenario: A plate-only order runs as a Vial queue once its plate samples are treated as vials
    Given the queue app is open as an employee
    When I set "Tech Area" to "Proteomics"
    And I select order 37180
    Then the "Queue Type" picker offers "Plate"
    And the "Queue Type" picker does not offer "Vial"
    And the sample table has a plate position column
    When I run the plate samples as vials
    Then the "Queue Type" picker offers "Vial"
    And the "Queue Type" picker does not offer "Plate"
    And the selection banner reports 12 samples
    And the sample table has no plate position column

  Scenario: A vial-only order does not offer the option
    Given the queue app is open as an employee
    When I set "Tech Area" to "Proteomics"
    And I select order 37182
    Then running plate samples as vials is not offered

  Scenario: Edits follow a converted sample when another order is added
    Given a plate queue with one excluded sample and one renamed and reordered sample
    When I run the plate samples as vials and add another order
    Then the exclusion, name and order are preserved in the exported queue
    And switching back to plates restores the original wells
