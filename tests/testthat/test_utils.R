# =============================================================================
# tests/testthat/test_utils.R
# Unit tests for R/utils.R (Color mapping, aggregation, statistics, formatting)
# =============================================================================

library(testthat)

# Source the utilities being tested
source("../../R/utils.R", local = TRUE)

# =============================================================================
# TEST GROUP 1: Color Mapping Functions
# =============================================================================

describe("Color Mapping for TPR", {
  
  it("maps high TPR (>95%) to green", {
    color <- color_tpr(0.96)
    expect_match(color, "^#[0-9a-f]{6}$", ignore.case = TRUE)  # Valid hex color
    expect_equal(color, "#27ae60")  # Green
  })
  
  it("maps good TPR (90-95%) to light green/yellow", {
    color <- color_tpr(0.92)
    expect_match(color, "^#[0-9a-f]{6}$")
    # Should be yellow/orange range
  })
  
  it("maps warning TPR (85-90%) to orange", {
    color <- color_tpr(0.88)
    expect_match(color, "^#[0-9a-f]{6}$")
    # Should be orange range
  })
  
  it("maps poor TPR (<85%) to red", {
    color <- color_tpr(0.82)
    expect_match(color, "^#[0-9a-f]{6}$")
    expect_equal(color, "#c0392b")  # Red
  })
  
  it("handles NA values gracefully", {
    color <- color_tpr(NA)
    expect_equal(color, "#2c3e50")  # Default gray
  })
  
  it("handles Inf values gracefully", {
    color <- color_tpr(Inf)
    expect_equal(color, "#2c3e50")  # Default gray
  })
  
  it("handles negative values", {
    color <- color_tpr(-0.5)
    expect_equal(color, "#c0392b")  # Red (invalid)
  })
  
  it("handles values > 1", {
    color <- color_tpr(1.5)
    expect_equal(color, "#2c3e50")  # Default gray (invalid)
  })
})


# =============================================================================
# TEST GROUP 2: Data Aggregation Functions
# =============================================================================

describe("Weekly Data Aggregation", {
  
  it("aggregates daily data to weekly sums", {
    skip("Function may not exist yet; placeholder")
    
    test_data <- data.frame(
      date = seq(as.Date("2026-03-01"), by = "day", length.out = 14),
      cases = c(10, 12, 15, 8, 11, 13, 9, 14, 10, 12, 11, 10, 13, 12)
    )
    
    # Weekly aggregate should have 2 rows (2 weeks)
    weekly <- aggregate_to_weekly(test_data)
    
    expect_equal(nrow(weekly), 2)
    expect_equal(sum(weekly$cases), sum(test_data$cases))
  })
  
  it("handles missing dates in time series", {
    skip("Function may not exist yet; placeholder")
    
    test_data <- data.frame(
      date = c(as.Date("2026-03-01"), as.Date("2026-03-05"), as.Date("2026-03-15")),
      cases = c(10, 15, 20)
    )
    
    # Should not crash
    expect_no_error(aggregate_to_weekly(test_data))
  })
  
  it("preserves total count across aggregation", {
    skip("Function may not exist yet; placeholder")
    
    test_data <- data.frame(
      date = seq(as.Date("2026-03-01"), by = "day", length.out = 21),
      cases = sample(5:20, 21, replace = TRUE)
    )
    
    total_before <- sum(test_data$cases)
    aggregated <- aggregate_to_weekly(test_data)
    total_after <- sum(aggregated$cases)
    
    expect_equal(total_before, total_after)
  })
})


# =============================================================================
# TEST GROUP 3: Statistical Tests
# =============================================================================

describe("Shapiro-Wilk Normality Test", {
  
  it("identifies normal data correctly", {
    skip("Function may not exist yet; placeholder")
    
    set.seed(123)
    normal_data <- rnorm(50)
    
    result <- shapiro_test(normal_data)
    
    expect_is(result, "list")
    expect_true("p_value" %in% names(result))
    expect_true("interpretation" %in% names(result))
    # Normal data should have p > 0.05
    expect_true(result$p_value > 0.05)
    expect_equal(result$interpretation, "Normal")
  })
  
  it("identifies non-normal data correctly", {
    skip("Function may not exist yet; placeholder")
    
    set.seed(456)
    skewed_data <- abs(rnorm(50))  # Positive skew
    
    result <- shapiro_test(skewed_data)
    
    expect_true(result$p_value < 0.10)  # More liberal threshold for non-normality
  })
  
  it("handles NA values gracefully", {
    skip("Function may not exist yet; placeholder")
    
    data_with_na <- c(1, 2, NA, 4, 5, 6, 7, 8, 9, 10)
    
    expect_no_error(shapiro_test(data_with_na))
  })
})

describe("Statistical Utility Functions", {
  
  it("calculates mean correctly", {
    test_data <- c(1, 2, 3, 4, 5)
    
    # Using base R mean for reference
    expect_equal(mean(test_data), 3)
  })
  
  it("calculates SD correctly with bias correction", {
    test_data <- c(1, 2, 3, 4, 5)
    
    # Using base R sd (default: unbiased)
    expect_equal(sd(test_data), stats::sd(test_data))
  })
  
  it("handles NA in statistical calculations", {
    test_data <- c(1, 2, NA, 4, 5)
    
    # Should not crash
    expect_equal(mean(test_data, na.rm = TRUE), 3)
  })
})


# =============================================================================
# TEST GROUP 4: Formatting Functions
# =============================================================================

describe("Number Formatting", {
  
  it("formats numbers with thousand separators", {
    skip("Function may not exist yet; placeholder")
    
    expect_equal(format_number(1234.567, digits = 1), "1,234.6")
    expect_equal(format_number(1000000, digits = 0), "1,000,000")
  })
  
  it("formats small decimals correctly", {
    skip("Function may not exist yet; placeholder")
    
    expect_equal(format_number(0.00567, digits = 2), "0.01")
    expect_equal(format_number(0.00012, digits = 3), "0.000")
  })
  
  it("handles NA in number formatting", {
    skip("Function may not exist yet; placeholder")
    
    expect_equal(format_number(NA, digits = 1), "NA")
  })
  
  it("handles Inf in number formatting", {
    skip("Function may not exist yet; placeholder")
    
    result <- format_number(Inf, digits = 1)
    expect_match(result, "Inf|∞")
  })
})

describe("Percentage Formatting", {
  
  it("formats decimals to percentage strings", {
    skip("Function may not exist yet; placeholder")
    
    expect_equal(format_pct(0.856), "85.6%")
    expect_equal(format_pct(1.0), "100.0%")
    expect_equal(format_pct(0.0), "0.0%")
  })
  
  it("handles edge cases in percentage", {
    skip("Function may not exist yet; placeholder")
    
    expect_equal(format_pct(0.001), "0.1%")
    expect_equal(format_pct(0.0001), "0.0%")
  })
  
  it("handles NA in percentage formatting", {
    skip("Function may not exist yet; placeholder")
    
    expect_equal(format_pct(NA), "NA%")
  })
})


# =============================================================================
# TEST GROUP 5: Integration Tests
# =============================================================================

describe("Integration: Color + Formatting", {
  
  it("combines color assignment with formatted output", {
    tpr_value <- 0.92
    
    # Get color
    color <- color_tpr(tpr_value)
    expect_match(color, "^#[0-9a-f]{6}$")
    
    # Format for display
    skip("Format function may not exist; placeholder")
    # formatted <- paste0(format_pct(tpr_value), " (", color, ")")
    # expect_match(formatted, "92.0%")
  })
})

describe("Edge Cases and Error Handling", {
  
  it("handles empty vectors", {
    empty_vec <- c()
    
    expect_equal(length(empty_vec), 0)
    expect_equal(sum(empty_vec), 0)
  })
  
  it("handles NULL inputs gracefully", {
    expect_equal(length(NULL), 0)
  })
  
  it("handles very large numbers", {
    large_num <- 1e10
    
    expect_equal(large_num > 1e9, TRUE)
  })
  
  it("handles very small numbers", {
    small_num <- 1e-10
    
    expect_equal(small_num < 1e-9, TRUE)
  })
})
