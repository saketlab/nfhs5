# Glue code only. The allowlist and the suppression are in R/mcp.R. nfhs5_mcp_server() sources this file.

library(nfhs5)

.mcp_con <- nfhs5_connect(Sys.getenv("NFHS5_MCP_DATA_DIR"), read_only = TRUE)

.mcp_domains <- nfhs5_mcp_list_domains()$domain
# The labels do not change. Get them one time when the server starts.
.mcp_variables <- stats::setNames(lapply(.mcp_domains, nfhs5_mcp_list_variables, con = .mcp_con), .mcp_domains)

.domain_arg <- ellmer::type_enum(.mcp_domains, "Domain from list_domains().")
.state_code_arg <- ellmer::type_integer("v024 state code from list_states(). For all-India, do not give a value.", required = FALSE)
# The op values come from the default of nfhs5_mcp_proportion()
.op_arg <- ellmer::type_enum(eval(formals(nfhs5_mcp_proportion)$op), "Comparison operator.")

list(
  list_domains = ellmer::tool(
    function() nfhs5_mcp_list_domains(),
    name = "list_domains",
    description = paste(
      "List the research domains of this server, and the variables",
      "available in each domain. Aggregate/summary statistics only. This",
      "server never gives individual-respondent records."
    )
  ),

  list_variables = ellmer::tool(
    function(domain) .mcp_variables[[match.arg(domain, .mcp_domains)]],
    name = "list_variables",
    description = "List the variables available in one domain, and which variables you can use as a group_var.",
    arguments = list(
      domain = .domain_arg
    )
  ),

  list_states = ellmer::tool(
    function() nfhs5_mcp_list_states(),
    name = "list_states",
    description = "List state codes (for the state_code argument) and their names."
  ),

  summary_stats = ellmer::tool(
    function(domain, outcome_var, group_var = NULL, state_code = NULL) {
      nfhs5_mcp_summary_stats(.mcp_con, domain, outcome_var, group_var, state_code)
    },
    name = "summary_stats",
    description = paste(
      "Weighted mean of a numeric variable, for India or by state/group.",
      "Gives n, mean_unweighted, mean_weighted for each group. The server",
      "suppresses cells with less than the minimum number of respondents (refer to the note column)."
    ),
    arguments = list(
      domain = .domain_arg,
      outcome_var = ellmer::type_string("Numeric variable to summarize. Refer to list_variables()."),
      group_var = ellmer::type_string(
        "Categorical variable to group by (groupable = TRUE in list_variables()). For a single national/state estimate, do not give a value.",
        required = FALSE
      ),
      state_code = .state_code_arg
    )
  ),

  proportion = ellmer::tool(
    function(domain, var, op, value, group_var = NULL, state_code = NULL) {
      nfhs5_mcp_proportion(.mcp_con, domain, var, op, value, group_var, state_code)
    },
    name = "proportion",
    description = paste(
      "Weighted share of respondents that agree with a condition on one variable",
      "(for example anemia level 'in' '1,2,3' for any anemia). The suppression",
      "guarantee is the same as for summary_stats."
    ),
    arguments = list(
      domain = .domain_arg,
      var = ellmer::type_string("Variable for the condition. Refer to list_variables()."),
      op = .op_arg,
      value = ellmer::type_string("Numeric value, or comma-separated codes for op='in' (for example '1,2,3')."),
      group_var = ellmer::type_string("Categorical variable to group by. For one total estimate, do not give a value.", required = FALSE),
      state_code = .state_code_arg
    )
  ),

  correlation = ellmer::tool(
    function(domain, var_x, var_y, state_code = NULL) {
      nfhs5_mcp_correlation(.mcp_con, domain, var_x, var_y, state_code)
    },
    name = "correlation",
    description = paste(
      "Pearson correlation between two numeric variables, for India or",
      "for one state. A single DuckDB aggregate query calculates it.",
      "Respondent-level values never come into this process."
    ),
    arguments = list(
      domain = .domain_arg,
      var_x = ellmer::type_string("First numeric variable. Refer to list_variables()."),
      var_y = ellmer::type_string("Second numeric variable. Refer to list_variables()."),
      state_code = .state_code_arg
    )
  )
)
