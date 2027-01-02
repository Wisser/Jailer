/*
 * Copyright 2007 - 2026 Ralf Wisser.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *      http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package net.sf.jailer.ui.ai;

import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.net.HttpURLConnection;
import java.net.MalformedURLException;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.sql.SQLException;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.BooleanSupplier;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.ObjectNode;

import net.sf.jailer.ExecutionContext;
import net.sf.jailer.database.Session;
import net.sf.jailer.datamodel.Association;
import net.sf.jailer.datamodel.Column;
import net.sf.jailer.datamodel.DataModel;
import net.sf.jailer.datamodel.Table;
import net.sf.jailer.ui.ai.AIProviderConfig.ProviderType;
import net.sf.jailer.ui.util.UISettings;
import net.sf.jailer.util.Quoting;
import net.sf.jailer.util.SqlUtil;

/**
 * Sends a natural-language question together with the current data-model schema
 * to an AI API and returns the generated SQL.
 * Supports Anthropic and OpenAI-compatible endpoints (OpenAI, Azure, Groq, Ollama, OpenRouter, ...).
 * Uses HttpURLConnection with a curl subprocess fallback to handle proxies that strip
 * the Authorization header.
 */
public class AIQueryAssistant {

    private static final Logger _log = LoggerFactory.getLogger("ai_api");
    private static final ObjectMapper MAPPER = new ObjectMapper();

    /** Round-robin mock: enable via -Djailer.ai.mock=true or set programmatically. */
    public static volatile boolean MOCK_ENABLED = Boolean.parseBoolean(System.getProperty("jailer.ai.mock"));
    private static final AtomicInteger MOCK_INDEX = new AtomicInteger(0);
    private static String[] MOCK_SQL = {
    		"This SQL query calculates the total salary per department in an organization.\n\n**Query Breakdown:**\n\n1. `SELECT`: The keyword used to select data from a database.\n   - `D.NAME AS DEPT_NAME` selects the name of each department from the `DEPARTMENT` table and aliases this column as `DEPT_NAME`.\n   - `SUM(E.SALARY) AS TOTAL_SALARY` calculates the total salary earned by employees in each department from the `EMPLOYEE` table, aliasing this sum as `TOTAL_SALARY`.\n\n2. `FROM`: Specifies the tables to retrieve data from.\n   - `DEPARTMENT AS D` refers to the `DEPARTMENT` table and assigns an alias of `D` for use throughout the query.\n\n3. `INNER JOIN EMPLOYEE AS E ON D.DEPTNO = E.DEPTNO` merges rows between `DEPARTMENT` and `EMPLOYEE` based on matching department numbers (`DEPTNO`). \n   - `E` assigns an alias to the `EMPLOYEE` table's results for easier reference.\n   - The `ON` keyword states that for each department, a row should be included in the merger if it has an employee with the same `DEPTNO`.\n\n4. `GROUP BY`: Groups rows to aggregate values.\n   - In this case, the query groups each department (defined by its name) after merging rows from the joined tables. This aggregation allows ` TOTAL_SALARY` to be calculated for each group.\n\n**Result:**\n\nThe query will produce a result table that includes:\n\n- The names of all departments (`DEPT_NAME`)\n- For each department:\n  - The total salary earned by employees in that department (`TOTAL_SALARY`).\n\nFor example, if the original tables contain the following data:\n\n| DEPTNO | NAME     | JOBS            |\n|--------|----------|-----------------|\n| 1      | A Company| C-Suite         |\n| 2      | B Corp   | Software Team    |\n\n| DEPTNO | EMPNO | NAME          | SALARY | JOB        |\n|--------|-------|---------------|--------|------------|\n| 1     | E2020 | John Smith | $100000 | President  |\n| 1     | E2000 | Jane White  | $60000 | COO        |\n| 2     | E2015 | Martin Brown | $75000 | Software    |\n\nThe query would return:\n```\nDEPT_NAME   TOTAL_SALARY\nA Company  $100300\nB Corp      $75000 \n```",
    		"\n```sql\nSELECT\n     C.FIRST_NAME AS CUSTOMER_FIRST_NAME,\n     C.LAST_NAME AS CUSTOMER_LAST_NAME,\n     SUM(P.AMOUNT) AS TOTAL_REVENUE,\n     COUNT(R.RENTAL_ID) AS NUMBER_OF_RENTALS,\n     CI.CITY AS CUSTOMER_CITY\nFROM\n     CUSTOMER AS C\n     JOIN PAYMENT AS P ON C.CUSTOMER_ID = P.CUSTOMER_ID\n     LEFT JOIN RENTAL AS R ON C.CUSTOMER_ID = R.CUSTOMER_ID\n     LEFT JOIN ADDRESS AS A ON C.ADDRESS_ID = A.ADDRESS_ID\n     LEFT JOIN CITY AS CI ON A.CITY_ID = CI.CITY_ID\nGROUP BY\n     C.FIRST_NAME,\n     C.LAST_NAME,\n     CI.CITY\nORDER BY\n     TOTAL_REVENUE DESC\nLIMIT\n     10;\n```\n--ENDOFSQL\n\nThe SQL query retrieves the top 10 customers based on their total revenue generated through payments. Let's break down the query step-by-step:\n\n1. **`SELECT` Clause:**\n   - `C.FIRST_NAME AS CUSTOMER_FIRST_NAME`: Selects the first name of the customer and aliases it as `CUSTOMER_FIRST_NAME`.\n   - `C.LAST_NAME AS CUSTOMER_LAST_NAME`: Selects the last name of the customer and aliases it as `CUSTOMER_LAST_NAME`.\n   - `SUM(P.AMOUNT) AS TOTAL_REVENUE`: Calculates the sum of the `AMOUNT` column from the `PAYMENT` table (aliased as `P`) for each customer, representing their total revenue, and aliases it as `TOTAL_REVENUE`.\n   - `COUNT(R.RENTAL_ID) AS NUMBER_OF_RENTALS`: Counts the number of rentals (`RENTAL_ID` from the `RENTAL` table, aliased as `R`) for each customer and aliases it as `NUMBER_OF_RENTALS`.  Because of the `LEFT JOIN`, even customers without rentals will be included and will have a rental count of 0.\n   - `CI.CITY AS CUSTOMER_CITY`: Selects the city name from the `CITY` table (aliased as `CI`) where the customer's address is located, and aliases it as `CUSTOMER_CITY`.\n\n2. **`FROM` and `JOIN` Clauses:**\n   - `FROM CUSTOMER AS C`: Starts the query from the `CUSTOMER` table, aliased as `C`.\n   - `JOIN PAYMENT AS P ON C.CUSTOMER_ID = P.CUSTOMER_ID`:  Performs an inner join between the `CUSTOMER` and `PAYMENT` tables based on the matching `CUSTOMER_ID`.  This ensures that only customers who have made payments are included in the results.\n   - `LEFT JOIN RENTAL AS R ON C.CUSTOMER_ID = R.CUSTOMER_ID`: Performs a left join between the `CUSTOMER` and `RENTAL` tables based on the matching `CUSTOMER_ID`. This includes all customers, even those without any rentals, by including the rental details when available. If a customer hasn't made any rentals, the rental-related columns will contain `NULL` values.\n   - `LEFT JOIN ADDRESS AS A ON C.ADDRESS_ID = A.ADDRESS_ID`: Performs a left join between the `CUSTOMER` and `ADDRESS` tables based on the matching `ADDRESS_ID`. This links customers to their addresses.\n   - `LEFT JOIN CITY AS CI ON A.CITY_ID = CI.CITY_ID`: Performs a left join between the `ADDRESS` and `CITY` tables based on the matching `CITY_ID`. This links addresses to the cities they are located in.\n\n3. **`GROUP BY` Clause:**\n   - `GROUP BY C.FIRST_NAME, C.LAST_NAME, CI.CITY`: Groups the results by the customer's first name, last name, and city. This is necessary because of the aggregate functions (`SUM` and `COUNT`) used in the `SELECT` clause.  The grouping ensures that the revenue and rental count are calculated for each unique customer and city combination.\n\n4. **`ORDER BY` Clause:**\n   - `ORDER BY TOTAL_REVENUE DESC`: Sorts the results in descending order based on the `TOTAL_REVENUE`, placing the customers with the highest revenue at the top.\n\n5. **`LIMIT` Clause:**\n   - `LIMIT 10`: Limits the output to the top 10 customers with the highest revenue.\n",
    		"Potential performance issues remain consistent with the previous analysis, but let's elaborate with some H2 specifics:\r\n"
    		+ "\r\n"
    		+ "1. **Lack of Indexes (Critical):**  As stated before, lacking indexes on join columns will severely hurt performance, especially in H2.  The query optimizer relies heavily on indexes for efficient execution.  Specifically, indexes are needed on `PROJECT_PARTICIPATION.EMPNO` and `PROJECT_PARTICIPATION.ROLE_ID`.\r\n"
    		+ "\r\n"
    		+ "2. **H2's In-Memory Nature:** H2 is often used as an in-memory database. While this provides fast access, the entire dataset *must* fit into memory. If the tables involved (particularly `PROJECT_PARTICIPATION`) are very large and cause memory pressure, performance will degrade drastically due to swapping to disk.\r\n"
    		+ "\r\n"
    		+ "3. **H2's Limited Query Optimizer:** H2's query optimizer is not as sophisticated as those found in larger database systems like PostgreSQL or Oracle. This means it might not always choose the optimal execution plan, even with indexes in place.  Complex queries might benefit from manual optimization or restructuring.\r\n"
    		+ "\r\n"
    		+ "4. **Table Statistics:** H2 relies on table statistics to estimate the cost of different execution plans. If these statistics are outdated (e.g., after a significant data load), the optimizer may make poor decisions.  Running `ANALYZE TABLE EMPLOYEE; ANALYZE TABLE PROJECT_PARTICIPATION; ANALYZE TABLE ROLE;` can help.  However, H2's ANALYZE TABLE isn't as robust as that of more mature database systems.\r\n"
    		+ "\r\n"
    		+ "5. **GROUP BY Performance:** The `GROUP BY E.EMPNO, R.DESCRIPTION` operation can be a bottleneck if there are a large number of unique combinations of employee numbers and role descriptions. H2's sorting and hashing algorithms might become inefficient with a very large number of groups.\r\n"
    		+ "\r\n"
    		+ "6. **Cardinality Concerns:** A high cardinality in either `EMPNO` or `ROLE_ID` within their respective tables could increase the resources needed for the joins and grouping.\r\n"
    		+ "\r\n"
    		+ "\r\n"
    		+ "\r\n"
    		+ "Optimization Suggestions (H2 Focused):\r\n"
    		+ "\r\n"
    		+ "*   **Indexes (Highest Priority):**  Create indexes on  `PROJECT_PARTICIPATION.EMPNO` and `PROJECT_PARTICIPATION.ROLE_ID`.\r\n"
    		+ "*   **ANALYZE TABLE:** Run `ANALYZE TABLE EMPLOYEE; ANALYZE TABLE PROJECT_PARTICIPATION; ANALYZE TABLE ROLE;` to update table statistics.  Run this after large data modifications.\r\n"
    		+ "*   **Data Size:** If possible, reduce the size of the `PROJECT_PARTICIPATION` table by archiving or summarizing old data if it's not frequently needed.\r\n"
    		+ "*   **H2 Configuration:** Review H2's configuration parameters related to memory allocation (`-Xmx`) and caching.  Ensure sufficient memory is allocated to H2.\r\n"
    		+ "* **Consider alternative database:** If performance remains unacceptable, and scalability is paramount, migrating to a more robust database system with a more sophisticated query optimizer might be necessary.\r\n"
    		+ "\r\n"
    		+ "",
    		
    		"SELECT\r\n"
                    + "     A.ACTOR_ID,\r\n"
                    + "     A.FIRST_NAME,\r\n"
                    + "     A.LAST_NAME,\r\n"
                    + "     COUNT(R.RENTAL_ID) AS RENTAL_COUNT\r\n"
                    + "FROM\r\n"
                    + "     ACTOR A\r\n"
                    + "JOIN FILM_ACTOR FA ON FA.ACTOR_ID = A.ACTOR_ID\r\n"
                    + "     JOIN FILM F ON F.FILM_ID = FA.FILM_ID\r\n"
                    + "     JOIN INVENTORY I ON I.FILM_ID = F.FILM_ID\r\n"
                    + "     JOIN RENTAL R ON R.INVENTORY_ID = I.INVENTORY_ID\r\n"
                    + "GROUP BY\r\n"
                    + "     A.ACTOR_ID,\r\n"
                    + "     A.FIRST_NAME,\r\n"
                    + "     A.LAST_NAME;"
                    + " \n"
                    + "The SQL query calculates the number of employees associated with each role in a project.It joins the `PROJECT_PARTICIPATION` table with the `ROLE` table on their respective `ROLE_ID` columns.It then groups the results by `ROLE_DESCRIPTION`\r\n"
                    + "and counts the number of employees (`EMPNO`) within each role,\r\n"
                    + "presenting the role description\r\n"
                    + "and employee count as `ROLE_DESCRIPTION`\r\n"
                    + "and `EMPLOYEE_COUNT` respectively.Essentially,\r\n"
                    + "it provides a summary of how many employees are assigned to each role across all projects.",
                    "x",
                    "SELECT\r\n"
                            + "     A.ACTOR_ID,\r\n"
                            + "     A.FIRST_NAME,\r\n"
                            + "     COUNT(R.RENTAL_ID) AS RENTAL_COUNT\r\n"
                            + "FROM\r\n"
                            + "     ACTOR A\r\n"
                            + "JOIN FILM_ACTOR FA ON FA.ACTOR_ID = A.ACTOR_ID\r\n"
                            + "     JOIN FILM F ON F.FILM_ID = FA.FILM_ID\r\n"
                            + "     JOIN INVENTORY I ON I.FILM_ID = F.FILM_ID\r\n"
                            + "     JOIN RENTAL R ON R.INVENTORY_ID = I.INVENTORY_ID\r\n"
                            + "GROUP BY\r\n"
                            + "     A.ACTOR_ID,\r\n"
                            + "     A.FIRST_NAME,\r\n"
                            + "     A.LAST_NAME"
                            + "\n\n"
                            + "The SQL query calculates the number of employees associated with each role in a project.It joins the `PROJECT_PARTICIPATION` table with the `ROLE` table on their respective `ROLE_ID` columns.It then groups the results by `ROLE_DESCRIPTION`\r\n"
                            + "and counts the number of employees (`EMPNO`) within each role,\r\n"
                            + "presenting the role description\r\n"
                            + "and employee count as `ROLE_DESCRIPTION`\r\n"
                            + "and `EMPLOYEE_COUNT` respectively.Essentially,\r\n"
                            + "it provides a summary of how many employees are assigned to each role across all projects.",
                            "x",
                			
                			"Select 1;\n--endofsql\n\n\n```markdown\n## Explanation of the SQL Query:\n\nThe query `SELECT * FROM FILM_CATEGORY;` is a straightforward SQL statement that retrieves all data from the `FILM_CATEGORY` table.\n\n**Breakdown:**\n\n*   `SELECT *`:  This part instructs the database to select all columns present in the table. The asterisk (`*`) is a wildcard character representing all columns.\n*   `FROM FILM_CATEGORY`: This specifies the table from which the data should be retrieved, which in this case is `FILM_CATEGORY`.\n\n**Purpose:**\n\nThe `FILM_CATEGORY` table acts as a junction table (or associating entity) to implement a many-to-many relationship between `FILM` and `CATEGORY` tables.  Each row in this table represents a particular film being associated with a specific category.  Therefore, running this query returns a list of all film-category associations in the database.  The resulting output would contain `FILM_ID` and `CATEGORY_ID` for each association, along with a timestamp indicating the last update.\n```",
                			"\n```markdown\n## Explanation of the SQL Query:\n\nThe query `SELECT * FROM FILM_CATEGORY;` is a straightforward SQL statement that retrieves all data from the `FILM_CATEGORY` table.\n\n**Breakdown:**\n\n*   `SELECT *`:  This part instructs the database to select all columns present in the table. The asterisk (`*`) is a wildcard character representing all columns.\n*   `FROM FILM_CATEGORY`: This specifies the table from which the data should be retrieved, which in this case is `FILM_CATEGORY`.\n\n**Purpose:**\n\nThe `FILM_CATEGORY` table acts as a junction table (or associating entity) to implement a many-to-many relationship between `FILM` and `CATEGORY` tables.  Each row in this table represents a particular film being associated with a specific category.  Therefore, running this query returns a list of all film-category associations in the database.  The resulting output would contain `FILM_ID` and `CATEGORY_ID` for each association, along with a timestamp indicating the last update.\n```",
                			
                			
    };
    
    private static final Pattern AI_COMMENT_PATTERN = Pattern.compile(
            "\\A\\s*/\\*\\s*AI:\\s*(.+?)\\s*\\*/",
            Pattern.DOTALL | Pattern.CASE_INSENSITIVE);

    public static String generateSQL(String question, List<ConversationMessage> history,
            DataModel dataModel, String dbmsName, AIProviderConfig config, Session session) throws IOException, SQLException {
        return generateSQL(question, history, dataModel, dbmsName, config, null, session);
    }

    public static String generateSQL(String question, List<ConversationMessage> history,
            DataModel dataModel, String dbmsName, AIProviderConfig config,
            String systemPromptTemplate, Session session) throws IOException, SQLException {
        return generateSQL(question, history, dataModel, dbmsName, config, systemPromptTemplate, false, false, session);
    }

    public static String generateSQL(String question, List<ConversationMessage> history,
            DataModel dataModel, String dbmsName, AIProviderConfig config,
            String systemPromptTemplate, boolean smartSelection, Session session) throws IOException, SQLException {
        return generateSQL(question, history, dataModel, dbmsName, config, systemPromptTemplate, smartSelection, false, session);
    }

    public static String generateSQL(String question, List<ConversationMessage> history,
            DataModel dataModel, String dbmsName, AIProviderConfig config,
            String systemPromptTemplate, boolean smartSelection, boolean omitColumnTypes, Session session) throws IOException, SQLException {
        return generateSQL(question, history, dataModel, dbmsName, config, systemPromptTemplate, smartSelection, omitColumnTypes, null, session);
    }

    public static String generateSQL(String question, List<ConversationMessage> history,
            DataModel dataModel, String dbmsName, AIProviderConfig config,
            String systemPromptTemplate, boolean smartSelection, boolean omitColumnTypes,
            AtomicReference<Runnable> abortRef, Session session) throws IOException, SQLException {
        return generateSQL(question, history, dataModel, dbmsName, config, systemPromptTemplate,
                smartSelection, omitColumnTypes, abortRef, null, null, session);
    }

    public static String generateSQL(String question, List<ConversationMessage> history,
            DataModel dataModel, String dbmsName, AIProviderConfig config,
            ExecutionContext executionContext, AtomicReference<Runnable> abortRef, Session session) throws IOException, SQLException {
        return generateSQL(question, history, dataModel, dbmsName, config, executionContext, abortRef, null, session);
    }

    public static String generateSQL(String question, List<ConversationMessage> history,
            DataModel dataModel, String dbmsName, AIProviderConfig config,
            ExecutionContext executionContext, AtomicReference<Runnable> abortRef,
            BooleanSupplier confirmFullSchema, Session session) throws IOException, SQLException {
        validateConfig(config);
        boolean omitColumnTypes = loadOmitColumnTypes(config, executionContext);
        boolean smartSelection  = loadSmartSelection(config, executionContext);
        return generateSQL(question, history, dataModel, dbmsName, config,
                loadSystemPromptTemplate(), smartSelection, omitColumnTypes, abortRef, confirmFullSchema,
                loadFirstPassSystemPromptTemplate(), session);
    }

    public static void validateConfig(AIProviderConfig config) throws IOException {
        if (config.providerType.requiresApiKey && config.apiKey.trim().isEmpty()) {
            throw new IOException("No API key configured. Please enter an API key in the AI Assistant settings.");
        }
    }

    public static String generateSQL(String question, List<ConversationMessage> history,
            DataModel dataModel, String dbmsName, AIProviderConfig config,
            String systemPromptTemplate, boolean smartSelection, boolean omitColumnTypes,
            AtomicReference<Runnable> abortRef, BooleanSupplier confirmFullSchema, Session session) throws IOException, SQLException {
        return generateSQL(question, history, dataModel, dbmsName, config, systemPromptTemplate,
                smartSelection, omitColumnTypes, abortRef, confirmFullSchema, null, session);
    }

    public static String generateSQL(String question, List<ConversationMessage> history,
            DataModel dataModel, String dbmsName, AIProviderConfig config,
            String systemPromptTemplate, boolean smartSelection, boolean omitColumnTypes,
            AtomicReference<Runnable> abortRef, BooleanSupplier confirmFullSchema,
            String firstPassSystemPromptTemplate, Session session) throws IOException, SQLException {
        return generateSQL(question, history, dataModel, dbmsName, config, systemPromptTemplate,
                smartSelection, omitColumnTypes, abortRef, confirmFullSchema,
                firstPassSystemPromptTemplate, null, session);
    }

    public static String generateSQL(String question, List<ConversationMessage> history,
            DataModel dataModel, String dbmsName, AIProviderConfig config,
            String systemPromptTemplate, boolean smartSelection, boolean omitColumnTypes,
            AtomicReference<Runnable> abortRef, BooleanSupplier confirmFullSchema,
            String firstPassSystemPromptTemplate, AtomicReference<String> rawResponseRef, Session session) throws IOException, SQLException {
        return generateSQL(question, history, dataModel, dbmsName, config, systemPromptTemplate,
                smartSelection, omitColumnTypes, abortRef, confirmFullSchema,
                firstPassSystemPromptTemplate, rawResponseRef, session, null);
    }

    public static String generateSQL(String question, List<ConversationMessage> history,
            DataModel dataModel, String dbmsName, AIProviderConfig config,
            String systemPromptTemplate, boolean smartSelection, boolean omitColumnTypes,
            AtomicReference<Runnable> abortRef, BooleanSupplier confirmFullSchema,
            String firstPassSystemPromptTemplate, AtomicReference<String> rawResponseRef,
            Session session, AtomicReference<Boolean> smartSelectionFallbackRef) throws IOException, SQLException {
        if (MOCK_ENABLED) {
            int idx = MOCK_INDEX.getAndIncrement() % MOCK_SQL.length;
            _log.debug("MOCK mode: returning MOCK_SQL[{}]", idx);
            try {
				Thread.sleep(1500);
			} catch (InterruptedException e) {
				e.printStackTrace();
			} // Simulate latency
            if (rawResponseRef != null) rawResponseRef.set(MOCK_SQL[idx]);
            return MOCK_SQL[idx];
        }
        Set<Table> relevantTables = null;
        if (smartSelection) {
            try {
                relevantTables = selectRelevantTables(question, history, dataModel, dbmsName, config, abortRef,
                        firstPassSystemPromptTemplate, session);
            } catch (IOException e) {
                if (Thread.currentThread().isInterrupted()) {
                    return "";
                }
                throw e;
            }
            if (relevantTables == null && !Thread.currentThread().isInterrupted()) {
                if (confirmFullSchema != null && !confirmFullSchema.getAsBoolean()) {
                    return "";
                }
            }
        }
        String schema = buildSchemaDescription(dataModel, relevantTables, omitColumnTypes);
        boolean isAnthropic = config.providerType == ProviderType.ANTHROPIC;
        ObjectNode body = buildRequestBody(question, history, schema, dbmsName, config, isAnthropic, systemPromptTemplate);
        JsonNode response;
        try {
            response = post(config, body, abortRef);
        } catch (IOException e) {
            if (!smartSelection && !Thread.currentThread().isInterrupted() && isContextLengthError(e)) {
                _log.warn("Context length exceeded with full schema - retrying with smart table selection ({})", e.getMessage());
                Set<Table> smartTables = null;
                try {
                    smartTables = selectRelevantTables(question, history, dataModel, dbmsName, config, abortRef, firstPassSystemPromptTemplate, session);
                } catch (IOException | SQLException ex) {
                    throw e;
                }
                if (smartTables == null) throw e;
                schema = buildSchemaDescription(dataModel, smartTables, omitColumnTypes);
                body = buildRequestBody(question, history, schema, dbmsName, config, isAnthropic, systemPromptTemplate);
                response = post(config, body, abortRef);
                if (smartSelectionFallbackRef != null) smartSelectionFallbackRef.set(Boolean.TRUE);
            } else {
                if (!smartSelection && !Thread.currentThread().isInterrupted()
                        && likelySchemaOverload(schema, dataModel, fetchContextWindowTokens(config))) {
                    throw new IOException(e.getMessage()
                        + "\n\nHint: The schema sent to the AI is large."
                        + " Enabling \"Relevant tables only\" (smart table selection) may resolve this issue.", e);
                }
                throw e;
            }
        }
        String rawText = extractText(response, isAnthropic).trim();
        if (rawResponseRef != null) rawResponseRef.set(rawText);
        String result = stripMarkdownCodeFence(rawText);
        if (result.endsWith(";")) {
			result = result.substring(0, result.length() - 1).trim();
		}
        if (rawResponseRef == null) {
        	UISettings.s21 += 10;
        }
        UISettings.s21 = (omitColumnTypes ? 1L : 0L) | (smartSelection ? 2L : 0L);
        return result;
    }

    /**
     * Returns true when the schema is likely large enough that smart table selection could help.
     * Uses 80% of the known context window when available; falls back to the 500-table heuristic.
     *
     * @param maxContextTokens provider context-window size in tokens, or null if unknown
     */
    public static boolean likelySchemaOverload(String schema, DataModel dataModel, Integer maxContextTokens) {
        if (maxContextTokens != null) {
            return schema.length() / 4 > maxContextTokens * 0.6; // Heuristic: average 4 chars per token, and schema should be well under context limit to leave room for question and answer.
        }
        return dataModel.getSortedTables().size() > 500;
    }

    private static boolean isContextLengthError(IOException e) {
        String msg = e.getMessage();
        if (msg == null) return false;
        String lower = msg.toLowerCase(Locale.ENGLISH);
        return lower.contains("context_length_exceeded")
            || lower.contains("too long")
            || lower.contains("maximum context length")
            || lower.contains("context window")
            || lower.contains("prompt is too long")
            || lower.contains("reduce the length");
    }

    private static String unquote(String name) {
        if (name == null || name.length() < 2) return "";
        char first = name.charAt(0), last = name.charAt(name.length() - 1);
        if ((first == '"' && last == '"') || (first == '`' && last == '`') || (first == '[' && last == ']')) {
            return name.substring(1, name.length() - 1);
        }
        return name;
    }

    private static String extractText(JsonNode response, boolean isAnthropic) throws IOException {
        if (isAnthropic) {
            JsonNode contentNode = response.path("content");
            if (contentNode.isArray() && contentNode.size() > 0) {
                return contentNode.get(0).path("text").asText("").trim();
            }
            throw new IOException("Unexpected response format: missing 'content' array. Response: " + response.toString());
        }
        // OpenAI Responses API: output[].content[] (type "output_text"), or the "output_text" convenience field
        JsonNode outputNode = response.path("output");
        if (outputNode.isArray()) {
            String outputText = response.path("output_text").asText("");
            if (!outputText.isEmpty()) {
                return outputText.trim();
            }
            StringBuilder sb = new StringBuilder();
            for (JsonNode item : outputNode) {
                if (!"message".equals(item.path("type").asText())) continue;
                for (JsonNode part : item.path("content")) {
                    if ("output_text".equals(part.path("type").asText())) {
                        sb.append(part.path("text").asText(""));
                    }
                }
            }
            if (sb.length() > 0) {
                return sb.toString().trim();
            }
            throw new IOException("Unexpected response format: empty 'output'. Response: " + response.toString());
        }
        // OpenAI-compatible: choices[0].message.content
        JsonNode choicesNode = response.path("choices");
        if (choicesNode.isArray() && choicesNode.size() > 0) {
            JsonNode firstChoice = choicesNode.get(0);
            JsonNode messageNode = firstChoice.path("message");
            String content = messageNode.path("content").asText("");
            if (!content.isEmpty()) {
                return content.trim();
            }
            String finishReason = firstChoice.path("finish_reason").asText("");
            if ("length".equals(finishReason)) {
                throw new IOException("Model response was cut off (finish_reason=length). Consider increasing the max tokens limit.");
            }
        }
        // Ollama-compatible: message.content
        JsonNode messageNode = response.path("message");
        if (!messageNode.isMissingNode() && !messageNode.isNull()) {
            String content = messageNode.path("content").asText("");
            if (!content.isEmpty()) {
                return content.trim();
            }
        }
        throw new IOException("Unexpected response format: empty or missing content. Response: " + response.toString());
    }

    public static Set<Table> selectRelevantTables(String question, List<ConversationMessage> history,
            DataModel dataModel, String dbmsName, AIProviderConfig config,
            AtomicReference<Runnable> abortRef, String firstPassSystemPromptTemplate, Session session) throws IOException, SQLException {
        List<Table> allTables = new ArrayList<>(dataModel.getSortedTables());
        LinkedHashSet<String> seen = new LinkedHashSet<>();
        StringBuilder tableList = new StringBuilder();
        Quoting quoting = new Quoting(session);
        for (Table t : allTables) {
            String raw = t.getName();
            int dot = raw.lastIndexOf('.');
            String simple = unquote(dot >= 0 ? raw.substring(dot + 1) : raw);
            if (seen.add(simple)) {
                tableList.append(quoting.quote(simple)).append("\n");
            }
        }

        String template = (firstPassSystemPromptTemplate != null && !firstPassSystemPromptTemplate.isEmpty())
                ? firstPassSystemPromptTemplate
                : loadFirstPassSystemPromptTemplate();
        if (template == null) {
            template = SystemPromptPanel.DEFAULT_FIRST_PASS_TEMPLATE;
        }
        String systemPrompt = template.replace("{dbmsName}", dbmsName);

        boolean isAnthropic = config.providerType == ProviderType.ANTHROPIC;
        boolean isResponsesApi = !isAnthropic && isResponsesApiUrl(config.apiUrl);
        ObjectNode body = MAPPER.createObjectNode();
        ArrayNode messages = newRequestBody(body, config, systemPrompt, isAnthropic, isResponsesApi);
        for (ConversationMessage msg : history) {
            ObjectNode m = messages.addObject();
            m.put("role", msg.role);
            m.put("content", msg.content);
        }
        ObjectNode userMsg = messages.addObject();
        userMsg.put("role", "user");
        userMsg.put("content", "Tables:\n" + tableList + "\nQuestion: " + question);

        JsonNode response = post(config, body, abortRef);
        String responseText = extractText(response, isAnthropic);

        Map<String, List<Table>> normalizedToActual = new HashMap<>();
        for (Table t : allTables) {
            String raw = t.getName();
            int dot = raw.lastIndexOf('.');
            String simpleKey = unquote(dot >= 0 ? raw.substring(dot + 1) : raw).toUpperCase(Locale.ENGLISH);
            normalizedToActual.computeIfAbsent(simpleKey, k -> new ArrayList<>()).add(t);
        }

        Set<Table> selected = new LinkedHashSet<>();
        String reIdentifier = "(?:[\"][^\"]+[\"])|(?:[`][^`]+[`])|(?:['][^']+['])|(?:[\\w]+)";
        Matcher wm = Pattern.compile("(?:(" + reIdentifier + ")\\s*\\.\\s*)?(" + reIdentifier + ")").matcher(responseText);
        while (wm.find()) {
            List<Table> matches = normalizedToActual.get(unquote(wm.group(2)).toUpperCase(Locale.ENGLISH));
            if (matches != null) selected.addAll(matches);
        }

        if (selected.isEmpty()) {
            _log.warn("Smart table selection returned no matching tables, falling back to full schema");
            return null;
        }
        return expandWithFkNeighbors(dataModel, selected);
    }

    /**
     * Asks the AI which single table is the best subject/starting table for the given extraction request.
     *
     * @return the matching Table, or null if the AI response could not be matched
     */
    public static Table selectSubjectTable(String question, DataModel dataModel, AIProviderConfig config,
            AtomicReference<Runnable> abortRef, String subjectSystemPrompt) throws IOException {
        List<Table> allTables = new ArrayList<>(dataModel.getSortedTables());
        StringBuilder tableList = new StringBuilder();
        Map<String, List<Table>> normalizedToActual = new HashMap<>();
        for (Table t : allTables) {
            String raw = t.getName();
            int dot = raw.lastIndexOf('.');
            String simple = unquote(dot >= 0 ? raw.substring(dot + 1) : raw);
            tableList.append(simple).append("\n");
            normalizedToActual.computeIfAbsent(simple.toUpperCase(Locale.ENGLISH), k -> new ArrayList<>()).add(t);
        }

        String systemPrompt = subjectSystemPrompt;
        boolean isAnthropic = config.providerType == ProviderType.ANTHROPIC;
        boolean isResponsesApi = !isAnthropic && isResponsesApiUrl(config.apiUrl);
        ObjectNode body = MAPPER.createObjectNode();
        ArrayNode messages = newRequestBody(body, config, systemPrompt, isAnthropic, isResponsesApi);
        String subjectUserMessage = "Tables:\n" + tableList + "\nRequest: " + question;
        writeClaudePrompt(systemPrompt, subjectUserMessage);
        ObjectNode userMsg = messages.addObject();
        userMsg.put("role", "user");
        userMsg.put("content", subjectUserMessage);

        JsonNode response = post(config, body, abortRef);
        String responseText = extractText(response, isAnthropic).trim();

        for (String token : responseText.split("[\\s,;]+")) {
            List<Table> matches = normalizedToActual.get(unquote(token).toUpperCase(Locale.ENGLISH));
            if (matches != null && !matches.isEmpty()) return matches.get(0);
        }
        return null;
    }

    private static Set<Table> expandWithFkNeighbors(DataModel dataModel, Set<Table> tables) {
        Set<Table> expanded = new LinkedHashSet<>(tables);
        for (Table table : tables) {
            for (Association assoc : table.associations) {
                expanded.add(assoc.destination);
            }
        }
        return expanded;
    }

    // -------------------------------------------------------------------------
    // Context-window discovery
    // -------------------------------------------------------------------------

    private static final ConcurrentHashMap<String, Optional<Integer>> CONTEXT_WINDOW_CACHE = new ConcurrentHashMap<>();

    public static Integer fetchContextWindowTokens(AIProviderConfig config) {
        String key = config.providerType.name() + ":" + config.apiUrl + ":" + config.model;
        Optional<Integer> cached = CONTEXT_WINDOW_CACHE.get(key);
        if (cached != null) return cached.orElse(null);
        Integer result = null;
        try {
            java.net.URL u = new java.net.URL(config.apiUrl);
            String base = u.getProtocol() + "://" + u.getHost() + (u.getPort() > 0 ? ":" + u.getPort() : "");
            switch (config.providerType) {
                case ANTHROPIC:
                    result = fetchAnthropicContextWindow(base, config.model, config.apiKey);
                    break;
                case OPENROUTER:
                    result = fetchModelListContextWindow(base + "/api/v1/models", config.model, config.apiKey);
                    break;
                case OLLAMA:
                    result = fetchOllamaContextWindow(base, config.model);
                    break;
                case AIMLAPI:
                    result = fetchAimlApiContextWindow(base, config.model);
                    break;
                case TRUSTEDROUTER:
                    // This model list is public, so no API key is sent with the request.
                    result = fetchModelListContextWindow(base + "/v1/models?output_modalities=text&view=compact", config.model, null);
                    break;
                case MARTLLM:
                    // This model list is public, so no API key is sent with the request.
                    result = fetchModelListContextWindow(base + "/v1/models", config.model, null);
                    break;
                case AIAPI_NETWORK:
                case QUICKSILVERPRO:
                    // These model lists depend on the key, so they are not public.
                    result = fetchModelListContextWindow(base + "/v1/models", config.model, config.apiKey);
                    break;
                default:
                    break;
            }
        } catch (Exception e) {
            _log.debug("Could not fetch context window for {} {}: {}", config.providerType, config.model, e.getMessage());
        }
        CONTEXT_WINDOW_CACHE.put(key, Optional.ofNullable(result));
        return result;
    }

    private static Integer fetchAnthropicContextWindow(String base, String model, String apiKey) throws IOException {
        JsonNode resp = getJson(base + "/v1/models/" + model, apiKey, true);
        if (resp == null) return null;
        JsonNode cw = resp.path("context_window");
        return cw.isNumber() ? cw.intValue() : null;
    }

    private static Integer fetchModelListContextWindow(String url, String model, String apiKey) throws IOException {
        JsonNode resp = getJson(url, apiKey, false);
        if (resp == null) return null;
        JsonNode data = resp.path("data");
        if (data.isArray()) {
            for (JsonNode m : data) {
                if (model.equals(m.path("id").asText())) {
                    JsonNode cl = m.path("context_length");
                    if (cl.isNumber()) return cl.intValue();
                }
            }
        }
        return null;
    }

    // The AI/ML API model list is public, so no API key is sent with this request.
    private static Integer fetchAimlApiContextWindow(String base, String model) throws IOException {
        JsonNode resp = getJson(base + "/v1/models", null, false);
        if (resp == null) return null;
        JsonNode data = resp.path("data");
        if (data.isArray()) {
            for (JsonNode m : data) {
                boolean matches = model.equals(m.path("id").asText());
                for (JsonNode alias : m.path("aliases")) {
                    matches |= model.equals(alias.asText());
                }
                if (matches) {
                    JsonNode cl = m.path("info").path("contextLength");
                    if (cl.isNumber()) return cl.intValue();
                }
            }
        }
        return null;
    }

    private static Integer fetchOllamaContextWindow(String base, String model) throws IOException {
        ObjectNode body = MAPPER.createObjectNode();
        body.put("model", model);
        HttpURLConnection conn = (HttpURLConnection) new java.net.URL(base + "/api/show").openConnection();
        conn.setRequestMethod("POST");
        conn.setRequestProperty("Content-Type", "application/json");
        conn.setConnectTimeout(5000);
        conn.setReadTimeout(10000);
        conn.setDoOutput(true);
        try (OutputStream os = conn.getOutputStream()) {
            os.write(MAPPER.writeValueAsBytes(body));
        }
        if (conn.getResponseCode() >= 400) return null;
        JsonNode resp;
        try (InputStream is = conn.getInputStream()) {
            resp = MAPPER.readTree(readAllBytes(is));
        }
        JsonNode info = resp.path("model_info");
        if (info.isObject()) {
            java.util.Iterator<java.util.Map.Entry<String, JsonNode>> fields = info.fields();
            while (fields.hasNext()) {
                java.util.Map.Entry<String, JsonNode> e = fields.next();
                if (e.getKey().endsWith(".context_length") && e.getValue().isNumber()) {
                    return e.getValue().intValue();
                }
            }
        }
        Matcher m = Pattern.compile("num_ctx\\s+(\\d+)").matcher(resp.path("parameters").asText(""));
        return m.find() ? Integer.parseInt(m.group(1)) : null;
    }

    private static JsonNode getJson(String url, String apiKey, boolean isAnthropic) throws IOException {
        HttpURLConnection conn = (HttpURLConnection) new java.net.URL(url).openConnection();
        conn.setRequestMethod("GET");
        conn.setRequestProperty("Content-Type", "application/json");
        if (isAnthropic) {
            conn.setRequestProperty("x-api-key", apiKey);
            conn.setRequestProperty("anthropic-version", "2023-06-01");
        } else if (apiKey != null && !apiKey.isEmpty()) {
            conn.setRequestProperty("Authorization", "Bearer " + apiKey);
        }
        conn.setConnectTimeout(5000);
        conn.setReadTimeout(10000);
        if (conn.getResponseCode() >= 400) return null;
        try (InputStream is = conn.getInputStream()) {
            return MAPPER.readTree(readAllBytes(is));
        }
    }

    public static String generateSQL(String question, DataModel dataModel, String dbmsName, AIProviderConfig config, Session session) throws IOException, SQLException {
        return generateSQL(question, Collections.emptyList(), dataModel, dbmsName, config, null, session);
    }

    public static void testConnection(AIProviderConfig config, AtomicReference<Runnable> abortRef) throws IOException {
        boolean isAnthropic = config.providerType == ProviderType.ANTHROPIC;
        boolean isResponsesApi = !isAnthropic && isResponsesApiUrl(config.apiUrl);
        ObjectNode body = MAPPER.createObjectNode();
        ArrayNode messages = newRequestBody(body, config, "You are a helpful assistant.", isAnthropic, isResponsesApi);
        ObjectNode userMsg = messages.addObject();
        userMsg.put("role", "user");
        userMsg.put("content", "Reply with just the word: \"OK\".");
        post(config, body, abortRef);
    }

    // Endpoints whose URL path ends in "/responses" are treated as the OpenAI Responses API
    // (top-level "input"/"instructions"/"max_output_tokens") instead of Chat Completions ("messages"/"max_tokens").
    private static boolean isResponsesApiUrl(String apiUrl) {
        try {
            String path = new URL(apiUrl).getPath();
            return path != null && path.replaceAll("/+$", "").toLowerCase(Locale.ENGLISH).endsWith("/responses");
        } catch (Exception e) {
            return false;
        }
    }

    private static final String MAX_TOKENS = "max_tokens";
    private static final String MAX_COMPLETION_TOKENS = "max_completion_tokens";

    // Newer OpenAI models (o-series, gpt-5 and later) reject "max_tokens" in Chat Completions and require
    // "max_completion_tokens", which older OpenAI models accept as well. Other OpenAI-compatible servers
    // (OpenRouter, Ollama, vLLM, ...) may only know "max_tokens", so the switch is limited to OpenAI's own hosts.
    private static String maxTokensParam(AIProviderConfig config, boolean isAnthropic, boolean isResponsesApi) {
        if (isResponsesApi) {
            return "max_output_tokens";
        }
        if (isAnthropic) {
            return MAX_TOKENS;
        }
        return isOpenAIHost(config.apiUrl) ? MAX_COMPLETION_TOKENS : MAX_TOKENS;
    }

    private static boolean isOpenAIHost(String apiUrl) {
        try {
            String host = new URL(apiUrl).getHost();
            if (host == null) {
                return false;
            }
            host = host.toLowerCase(Locale.ENGLISH);
            return host.equals("api.openai.com") || host.endsWith(".openai.azure.com");
        } catch (Exception e) {
            return false;
        }
    }

    // If the endpoint rejects the token-limit field name, returns the alternative name to retry with, else null.
    private static String alternativeMaxTokensParam(ObjectNode body, IOException e) {
        String msg = e.getMessage();
        if (msg == null || !msg.contains("Unsupported parameter")) {
            return null;
        }
        if (body.has(MAX_TOKENS) && msg.contains("'" + MAX_TOKENS + "'")) {
            return MAX_COMPLETION_TOKENS;
        }
        if (body.has(MAX_COMPLETION_TOKENS) && msg.contains("'" + MAX_COMPLETION_TOKENS + "'")) {
            return MAX_TOKENS;
        }
        return null;
    }

    private static ArrayNode newRequestBody(ObjectNode body, AIProviderConfig config, String systemPrompt,
            boolean isAnthropic, boolean isResponsesApi) {
        body.put("model", config.model);
        body.put(maxTokensParam(config, isAnthropic, isResponsesApi), config.maxTokens);
        body.put("stream", false);
        ArrayNode messages = body.putArray(isResponsesApi ? "input" : "messages");
        if (isAnthropic) {
            body.put("system", systemPrompt);
        } else if (isResponsesApi) {
            body.put("instructions", systemPrompt);
        } else {
            ObjectNode sysMsg = messages.addObject();
            sysMsg.put("role", "system");
            sysMsg.put("content", systemPrompt);
        }
        return messages;
    }

    private static ObjectNode buildRequestBody(String question, List<ConversationMessage> history,
            String schema, String dbmsName, AIProviderConfig config, boolean isAnthropic,
            String systemPromptTemplate) {
        boolean isResponsesApi = !isAnthropic && isResponsesApiUrl(config.apiUrl);
        // Schema lives in the system prompt so it is sent once, not repeated per user message.
        String systemPrompt = buildSystemPrompt(schema, dbmsName, systemPromptTemplate);
        writeClaudePrompt(systemPrompt, question);

        ObjectNode body = MAPPER.createObjectNode();
        ArrayNode messages = newRequestBody(body, config, systemPrompt, isAnthropic, isResponsesApi);
        for (ConversationMessage msg : history) {
            ObjectNode m = messages.addObject();
            m.put("role", msg.role);
            m.put("content", msg.content);
        }
        ObjectNode userMsg = messages.addObject();
        userMsg.put("role", "user");
        userMsg.put("content", question);
        return body;
    }

    private static void writeClaudePrompt(String systemPrompt, String userMessage) {
        if (System.getProperty("claude-prompt") == null) return;
        try {
            String content = systemPrompt + "\n\n---\n\n" + userMessage;
            java.nio.file.Files.write(
                java.nio.file.Paths.get("claude-prompt.txt"),
                content.getBytes(java.nio.charset.StandardCharsets.UTF_8));
        } catch (java.io.IOException e) {
            _log.warn("Failed to write claude-prompt.txt", e);
        }
    }

    private static JsonNode post(AIProviderConfig config, ObjectNode body,
            AtomicReference<Runnable> abortRef) throws IOException {
        validateConfig(config);
        try {
            return checkResponse(postOnce(config, body, abortRef), config.apiUrl);
        } catch (IOException e) {
            String alternative = alternativeMaxTokensParam(body, e);
            if (alternative == null || Thread.currentThread().isInterrupted()) {
                throw e;
            }
            String rejected = MAX_TOKENS.equals(alternative) ? MAX_COMPLETION_TOKENS : MAX_TOKENS;
            _log.info("Endpoint rejected '" + rejected + "', retrying with '" + alternative + "'");
            ObjectNode retryBody = body.deepCopy();
            retryBody.set(alternative, retryBody.remove(rejected));
            return checkResponse(postOnce(config, retryBody, abortRef), config.apiUrl);
        }
    }

    // Check the provider result after transport fallback: an HTTP 200 error must not
    // cause a second POST via curl, and incomplete output may already contain SQL.
    private static JsonNode checkResponse(JsonNode response, String apiUrl) throws IOException {
        if (response.hasNonNull("error") || "error".equals(response.path("type").asText())) {
            JsonNode error = response.hasNonNull("error") ? response.get("error") : response;
            String msg = error.path("message").asText(error.toString());
            throw new IOException("API error: " + msg + "\n  URL: " + apiUrl);
        }
        String status = response.path("status").asText();
        if ("incomplete".equals(status) || "failed".equals(status)) {
            String reason = response.path("incomplete_details").path("reason").asText("");
            if ("max_output_tokens".equals(reason)) {
                throw new IOException("Model response was cut off (max_output_tokens reached). Consider increasing the max tokens limit.");
            }
            throw new IOException("Model response " + status + (reason.isEmpty() ? "." : ": " + reason));
        }
        for (JsonNode item : response.path("output")) {
            if ("message".equals(item.path("type").asText()) && "incomplete".equals(item.path("status").asText())) {
                throw new IOException("Model response contains an incomplete message.");
            }
        }
        return response;
    }

    // Tries HttpURLConnection first; falls back to curl if the Authorization header
    // was silently dropped by a proxy (common in corporate environments).
    private static JsonNode postOnce(AIProviderConfig config, ObjectNode body,
            AtomicReference<Runnable> abortRef) throws IOException {
        if (Thread.currentThread().isInterrupted()) {
            throw new IOException("Request cancelled");
        }
        boolean isAnthropic = config.providerType == ProviderType.ANTHROPIC;
        boolean isResponsesApi = !isAnthropic && isResponsesApiUrl(config.apiUrl);
        String expectedPath = isResponsesApi ? "/v1/responses" : config.providerType.expectedUrlPath();
        String apiKey = config.apiKey;
        byte[] bodyBytes = MAPPER.writeValueAsBytes(body);
        IOException urlConnError;
        try {
            JsonNode result = postWithHttpURLConnection(config.apiUrl, apiKey, bodyBytes, isAnthropic, isResponsesApi, expectedPath, abortRef);
            UISettings.s19 = config.providerType.ordinal() + 1L;
            ++UISettings.s20;
            return result;
        } catch (IOException e) {
            if (Thread.currentThread().isInterrupted()) {
                throw e;
            }
            urlConnError = e;
        }
        try {
            JsonNode result = postWithCurl(config.apiUrl, apiKey, bodyBytes, isAnthropic, abortRef);
            UISettings.s19 = -config.providerType.ordinal() - 1;
            ++UISettings.s20;
            return result;
        } catch (IOException curlError) {
            UISettings.s20 += 10000;
            // If curl produced a real API error, prefer that message; otherwise use original.
            if (curlError.getMessage() != null && curlError.getMessage().startsWith("API error")) {
                throw curlError;
            }
            throw urlConnError;
        }
    }

    static final String AIMLAPI_HOST = "api.aimlapi.com";
    static final String TRUSTEDROUTER_HOST = "api.trustedrouter.com";
    static final String MARTLLM_HOST = "api.martllm.com";
    static final String INFER_HOST = "infer.flow7.org";
    static final String AIAPI_NETWORK_HOST = "api.aiapi.network";
    static final String QUICKSILVERPRO_HOST = "api.quicksilverpro.io";

    private static final String APP_TITLE = "Jailer";

    static boolean isTrustedRouterHost(String apiUrl) {
        try {
            return TRUSTEDROUTER_HOST.equalsIgnoreCase(new URL(apiUrl).getHost());
        } catch (MalformedURLException e) {
            return false;
        }
    }

    static boolean isMartLlmHost(String apiUrl) {
        try {
            return MARTLLM_HOST.equalsIgnoreCase(new URL(apiUrl).getHost());
        } catch (MalformedURLException e) {
            return false;
        }
    }

    static boolean isAiapiNetworkHost(String apiUrl) {
        try {
            return AIAPI_NETWORK_HOST.equalsIgnoreCase(new URL(apiUrl).getHost());
        } catch (MalformedURLException e) {
            return false;
        }
    }

    // Only forward credentials within the original AI/ML API, TrustedRouter, Xindu, MartLLM,
    // Infer, AI API (aiapi.network) or QuickSilver Pro origin.
    // Custom endpoints and the other providers keep their existing redirect policy.
    static boolean mayForwardCredentials(String fromUrl, String location) {
        try {
            URL from = new URL(fromUrl);
            if (!AIMLAPI_HOST.equalsIgnoreCase(from.getHost())
                    && !TRUSTEDROUTER_HOST.equalsIgnoreCase(from.getHost())
                    && !"xindu.xyz".equalsIgnoreCase(from.getHost())
                    && !INFER_HOST.equalsIgnoreCase(from.getHost())
                    && !MARTLLM_HOST.equalsIgnoreCase(from.getHost())
                    && !AIAPI_NETWORK_HOST.equalsIgnoreCase(from.getHost())
                    && !QUICKSILVERPRO_HOST.equalsIgnoreCase(from.getHost())) {
                return true;
            }
            URL to = new URL(from, location);
            return from.getHost().equalsIgnoreCase(to.getHost())
                    && from.getProtocol().equalsIgnoreCase(to.getProtocol())
                    && effectivePort(from) == effectivePort(to);
        } catch (MalformedURLException e) {
            return false;
        }
    }

    private static int effectivePort(URL url) {
        return url.getPort() == -1 ? url.getDefaultPort() : url.getPort();
    }

    private static JsonNode postWithHttpURLConnection(String apiUrl, String apiKey,
            byte[] bodyBytes, boolean isAnthropic, boolean isResponsesApi, String expectedPath, AtomicReference<Runnable> abortRef) throws IOException {
        String currentUrl = apiUrl;
        for (int redirects = 0; redirects < 5; redirects++) {
            URL url = new URL(currentUrl);
            HttpURLConnection conn = (HttpURLConnection) url.openConnection();
            conn.setInstanceFollowRedirects(false);
            try {
                conn.setRequestMethod("POST");
                conn.setRequestProperty("Content-Type", "application/json");
                if (isAnthropic) {
                    conn.setRequestProperty("x-api-key", apiKey);
                    conn.setRequestProperty("anthropic-version", "2023-06-01");
                } else {
                    conn.setRequestProperty("Authorization", "Bearer " + apiKey);
                }
                conn.setRequestProperty("User-Agent", "Application");
                if (isTrustedRouterHost(currentUrl) || isMartLlmHost(currentUrl) || isAiapiNetworkHost(currentUrl)) {
                    conn.setRequestProperty("X-Title", APP_TITLE);
                }
                conn.setDoOutput(true);
                conn.setConnectTimeout(15000);
                conn.setReadTimeout(60000);
                if (abortRef != null) {
                    abortRef.set(conn::disconnect);
                }
                if (Thread.currentThread().isInterrupted()) {
                    throw new IOException("Request cancelled");
                }

                String maskedKey = apiKey.length() > 8 ? apiKey.substring(0, 8) + "..." : "***";
                StringBuilder headers = new StringBuilder();
                headers.append("Content-Type: application/json\n  ");
                if (isAnthropic) {
                    headers.append("x-api-key: ").append(maskedKey).append("\n  ");
                    headers.append("anthropic-version: 2023-06-01\n  ");
                } else {
                    headers.append("Authorization: Bearer ").append(maskedKey).append("\n  ");
                }
                headers.append("User-Agent: Application");
                _log.debug("REQUEST POST {}\n  {}\n  Body: {}", currentUrl, headers,
                        new String(bodyBytes, StandardCharsets.UTF_8));

                try (OutputStream os = conn.getOutputStream()) {
                    os.write(bodyBytes);
                }

                int status = conn.getResponseCode();
                if (status == 301 || status == 302 || status == 307 || status == 308) {
                    String location = conn.getHeaderField("Location");
                    if (location == null) {
                        throw new IOException("Redirect without Location header\n  URL: " + currentUrl);
                    }
                    if (!mayForwardCredentials(currentUrl, location)) {
                        throw new IOException("Refusing to send the API key to another host on redirect\n  URL: " + currentUrl
                                + "\n  Location: " + location);
                    }
                    currentUrl = new URL(conn.getURL(), location).toExternalForm();
                    continue;
                }
                byte[] responseBytes;
                if (status >= 400) {
                    InputStream es = conn.getErrorStream();
                    if (es != null) {
                        responseBytes = readAllBytes(es);
                    } else {
                        try (InputStream is = conn.getInputStream()) {
                            responseBytes = readAllBytes(is);
                        } catch (IOException ignored) {
                            responseBytes = new byte[0];
                        }
                    }
                } else {
                    try (InputStream is = conn.getInputStream()) {
                        if (abortRef != null) {
                            abortRef.set(() -> { try { is.close(); } catch (IOException ignored2) {} conn.disconnect(); });
                        }
                        responseBytes = readAllBytes(is);
                    }
                }
                String responseBody = new String(responseBytes, StandardCharsets.UTF_8).trim();
                _log.debug("RESPONSE {}\n  Body: {}", status, responseBody);
                if (status >= 400) {
                    String msg = "API error " + status + ": " + parseErrorMessage(responseBytes, status);
                    if (status == 401) {
                        msg += " (check your API key)";
                    } else if (status == 404 || status == 405) {
                        msg += " (check your API URL — it must point to the chat endpoint, e.g. a path ending in \"" + expectedPath + "\", not just the server's base URL)";
                    }
                    msg += "\n  URL: " + currentUrl;
                    msg += "\n  (request details are in the debug log)";
                    throw new IOException(msg);
                }
                // Check if response is streamed
                String[] lines = responseBody.split("\\r?\\n");
                boolean looksLikeSSE = false;
                for (String line : lines) {
                    if (line.startsWith("data: ")) { looksLikeSSE = true; break; }
                }
                if (looksLikeSSE) {
                    // SSE streaming (OpenAI-compatible and Anthropic)
                    StringBuilder fullContent = new StringBuilder();
                    for (String line : lines) {
                        if (!line.startsWith("data: ")) continue;
                        String payload = line.substring(6).trim();
                        if (payload.equals("[DONE]")) break;
                        try {
                            JsonNode chunk = MAPPER.readTree(payload);
                            String type = chunk.path("type").asText();
                            if (chunk.hasNonNull("error") || "error".equals(type)) {
                                return chunk;
                            }
                            if (isAnthropic) {
                                if ("content_block_delta".equals(type)
                                        && "text_delta".equals(chunk.path("delta").path("type").asText())) {
                                    fullContent.append(chunk.path("delta").path("text").asText(""));
                                }
                            } else if (isResponsesApi) {
                                if ("response.failed".equals(type) || "response.incomplete".equals(type)) {
                                    return chunk.path("response");
                                }
                                if ("response.output_text.delta".equals(type)) {
                                    fullContent.append(chunk.path("delta").asText(""));
                                }
                            } else {
                                String delta = chunk.path("choices").path(0).path("delta").path("content").asText("");
                                if (!delta.isEmpty()) fullContent.append(delta);
                            }
                        } catch (IOException e) {
                            // skip invalid chunk
                        }
                    }
                    return buildSyntheticResponse(fullContent.toString(), isAnthropic);
                } else if (lines.length > 1 && responseBody.contains("\"done\":")) {
                    // Ollama NDJSON streaming
                    StringBuilder fullContent = new StringBuilder();
                    for (String line : lines) {
                        line = line.trim();
                        if (line.isEmpty()) continue;
                        try {
                            JsonNode lineNode = MAPPER.readTree(line);
                            if (lineNode.path("done").asBoolean()) break;
                            String content = lineNode.path("message").path("content").asText("");
                            if (!content.isEmpty()) fullContent.append(content);
                        } catch (IOException e) {
                            // skip invalid line
                        }
                    }
                    return buildSyntheticResponse(fullContent.toString(), isAnthropic);
                }
                return MAPPER.readTree(responseBytes);
            } finally {
                if (abortRef != null) {
                    abortRef.set(null);
                }
                conn.disconnect();
            }
        }
        throw new IOException("Too many redirects for " + apiUrl);
    }

    private static JsonNode postWithCurl(String apiUrl, String apiKey,
            byte[] bodyBytes, boolean isAnthropic, AtomicReference<Runnable> abortRef) throws IOException {
        List<String> cmd = new ArrayList<>();
        cmd.add("curl");
        cmd.add("-s");
        cmd.add("-f");
        cmd.add("-X"); cmd.add("POST");
        cmd.add("-H"); cmd.add("Content-Type: application/json");
        if (isAnthropic) {
            cmd.add("-H"); cmd.add("x-api-key: " + apiKey);
            cmd.add("-H"); cmd.add("anthropic-version: 2023-06-01");
        } else {
            cmd.add("-H"); cmd.add("Authorization: Bearer " + apiKey);
        }
        if (isTrustedRouterHost(apiUrl) || isMartLlmHost(apiUrl) || isAiapiNetworkHost(apiUrl)) {
            cmd.add("-H"); cmd.add("X-Title: " + APP_TITLE);
        }
        cmd.add("--data-binary"); cmd.add("@-");
        cmd.add(apiUrl);

        String maskedKeyCurl = apiKey.length() > 8 ? apiKey.substring(0, 8) + "..." : "***";
        StringBuilder headersCurl = new StringBuilder();
        headersCurl.append("Content-Type: application/json\n  ");
        if (isAnthropic) {
            headersCurl.append("x-api-key: ").append(maskedKeyCurl).append("\n  ");
            headersCurl.append("anthropic-version: 2023-06-01\n  ");
        } else {
            headersCurl.append("Authorization: Bearer ").append(maskedKeyCurl).append("\n  ");
        }
        _log.debug("REQUEST (curl fallback) POST {}\n  {}\n  Body: {}", apiUrl, headersCurl,
                new String(bodyBytes, StandardCharsets.UTF_8));

        Process process = new ProcessBuilder(cmd).start();
        if (abortRef != null) {
            abortRef.set(process::destroy);
        }
        try {
            try (OutputStream os = process.getOutputStream()) {
                os.write(bodyBytes);
            }
            byte[] responseBytes = readAllBytes(process.getInputStream());
            boolean finished = process.waitFor(60, TimeUnit.SECONDS);
            if (!finished) {
                process.destroy();
                throw new IOException("curl timed out");
            }
            int exitCode = process.exitValue();
            if (exitCode != 0) {
                byte[] errBytes = readAllBytes(process.getErrorStream());
                String errStr = new String(errBytes, StandardCharsets.UTF_8).trim();
                if (errStr.length() > 0) {
                    _log.debug("RESPONSE (curl) exitCode={} Body: {}", exitCode, errStr);
                    throw new IOException("API error " + exitCode + ": " + errStr + "\n  URL: " + apiUrl);
                }
                throw new IOException("curl failed with exit code " + exitCode + "\n  URL: " + apiUrl);
            }
            if (responseBytes.length == 0) {
                byte[] errBytes = readAllBytes(process.getErrorStream());
                String curlErr = new String(errBytes, StandardCharsets.UTF_8).trim();
                _log.debug("RESPONSE (curl) error: {}", curlErr);
                throw new IOException("curl error: " + curlErr + "\n  URL: " + apiUrl);
            }
            _log.debug("RESPONSE (curl)\n  Body: {}", new String(responseBytes, StandardCharsets.UTF_8));
            return MAPPER.readTree(responseBytes);
        } catch (InterruptedException e) {
            process.destroy();
            Thread.currentThread().interrupt();
            throw new IOException("curl process interrupted");
        } finally {
            if (abortRef != null) {
                abortRef.set(null);
            }
        }
    }

    private static JsonNode buildSyntheticResponse(String content, boolean isAnthropic) {
        ObjectNode response = MAPPER.createObjectNode();
        if (isAnthropic) {
            ArrayNode contentArray = response.putArray("content");
            ObjectNode textBlock = contentArray.addObject();
            textBlock.put("type", "text");
            textBlock.put("text", content);
        } else {
            ArrayNode choices = response.putArray("choices");
            ObjectNode message = choices.addObject().putObject("message");
            message.put("role", "assistant");
            message.put("content", content);
        }
        return response;
    }

    private static byte[] readAllBytes(InputStream is) throws IOException {
        ByteArrayOutputStream baos = new ByteArrayOutputStream();
        byte[] buf = new byte[8192];
        int n;
        while ((n = is.read(buf)) != -1) {
            if (Thread.currentThread().isInterrupted()) {
                throw new IOException("Request cancelled");
            }
            baos.write(buf, 0, n);
        }
        return baos.toByteArray();
    }

    private static String parseErrorMessage(byte[] responseBytes, int status) {
        if (responseBytes.length == 0) {
            return "HTTP " + status;
        }
        String responseJson = new String(responseBytes, StandardCharsets.UTF_8);
        try {
            JsonNode node = MAPPER.readTree(responseBytes);
            String msg = node.path("error").path("message").asText(null);
            if (msg == null) {
                msg = node.path("error").asText(null);
            }
            if (msg == null) {
                msg = node.path("message").asText(null);
            }
            if (msg != null && !msg.isEmpty()) {
                return msg + " (" + status + ")";
            }
            // Include full response body if no specific message found
            return responseJson.trim() + " (" + status + ")";
        } catch (IOException ignored) {
            // not JSON fall through
        }
        String raw = responseJson.trim();
        if (raw.startsWith("<") || raw.toLowerCase(Locale.ENGLISH).contains("<html")) {
            File htmlFile = new File(System.getProperty("java.io.tmpdir"), "jailer-ai-error.html");
            try (FileOutputStream fos = new FileOutputStream(htmlFile)) {
                fos.write(responseBytes);
            } catch (IOException ignored) {
            }
            return "HTTP " + status + " (HTML response saved to: " + htmlFile.getAbsolutePath() + ")";
        }
        // Include full response body in error message
        return "HTTP " + status + " - Response: " + raw;
    }

    private static String buildSystemPrompt(String schema, String dbmsName, String template) {
        String t = (template != null && !template.isEmpty())
            ? template
            : SystemPromptPanel.DEFAULT_TEMPLATE;
        return t.replace("{schema}", schema).replace("{dbmsName}", dbmsName)
                .replace("{separator}", SystemPromptPanel.ADVISOR_SQL_ANSWER_SEPARATOR);
    }

    public static String buildSchemaDescription(DataModel dataModel) {
        return buildSchemaDescription(dataModel, null, false);
    }

    public static String buildSchemaDescription(DataModel dataModel, Set<Table> relevantTables) {
        return buildSchemaDescription(dataModel, relevantTables, false);
    }

    public static String buildSchemaDescription(DataModel dataModel, Set<Table> relevantTables, boolean omitColumnTypes) {
        return buildSchemaDescription(dataModel, relevantTables, omitColumnTypes, true);
    }

    public static String buildSchemaDescription(DataModel dataModel, Set<Table> relevantTables, boolean omitColumnTypes, boolean includeForeignKeys) {
        List<Table> tables = new ArrayList<>(dataModel.getSortedTables());
        if (relevantTables != null) {
            tables.removeIf(t -> !relevantTables.contains(t));
        }
        StringBuilder sb = new StringBuilder();
        StringBuilder fkSb = includeForeignKeys ? new StringBuilder() : null;
        for (int i = 0; i < tables.size(); i++) {
            Table table = tables.get(i);
            sb.append(table.getName()).append("(");

            List<String> pkNames = new ArrayList<>();
            if (table.primaryKey != null) {
                for (Column c : table.primaryKey.getColumns()) {
                    pkNames.add(c.name);
                }
            }

            List<Column> columns = table.getColumns();
            for (int j = 0; j < columns.size(); j++) {
                if (j > 0) {
                    sb.append(", ");
                }
                Column col = columns.get(j);
                sb.append(col.name);
                if (!omitColumnTypes && col.type != null && !col.type.isEmpty()) {
                    sb.append(" ").append(col.toSQL("").substring(col.name.length()).trim());
                }
                if (pkNames.contains(col.name)) {
                    sb.append(" PK");
                }
            }
            sb.append(")\n");

            if (fkSb != null) {
                for (Association assoc : table.associations) {
                    if (!assoc.reversed) {
                        String fk = buildFkConstraint(assoc);
                        if (fk != null) {
                            fkSb.append(fk).append("\n");
                        }
                    }
                }
            }
        }

        if (fkSb != null && fkSb.length() > 0) {
            sb.append("\nForeign keys:\n").append(fkSb);
        }
        return sb.toString();
    }

    private static String buildFkConstraint(Association assoc) {
        String joinCond = assoc.getUnrestrictedJoinCondition();
        if (joinCond == null) return null;

        String srcName = assoc.source.getName();
        String dstName = assoc.destination.getName();

        String[] parts = joinCond.split("(?i)\\s+and\\s+");
        List<String> srcCols = new ArrayList<>();
        List<String> dstCols = new ArrayList<>();

        for (String part : parts) {
            String[] sides = part.split("\\s*=\\s*", 2);
            if (sides.length != 2) return joinFallback(srcName, dstName, joinCond);

            String leftR  = SqlUtil.replaceAliases(sides[0].trim(), srcName, dstName);
            String rightR = SqlUtil.replaceAliases(sides[1].trim(), srcName, dstName);

            String srcCol = colAfterTable(leftR, srcName);
            if (srcCol == null) srcCol = colAfterTable(rightR, srcName);
            String dstCol = colAfterTable(leftR, dstName);
            if (dstCol == null) dstCol = colAfterTable(rightR, dstName);

            if (srcCol == null || dstCol == null) return joinFallback(srcName, dstName, joinCond);
            srcCols.add(srcCol);
            dstCols.add(dstCol);
        }

        if (srcCols.isEmpty()) return joinFallback(srcName, dstName, joinCond);
        return "ALTER TABLE " + srcName
            + " ADD FOREIGN KEY (" + String.join(", ", srcCols) + ")"
            + " REFERENCES " + dstName + "(" + String.join(", ", dstCols) + ");";
    }

    private static String joinFallback(String srcName, String dstName, String joinCond) {
        String resolvedCond = SqlUtil.replaceAliases(joinCond, srcName, dstName);
        return "-- SELECT * FROM " + srcName + " JOIN " + dstName + " ON " + resolvedCond.trim() + ";";
    }

    private static String colAfterTable(String expr, String tableName) {
        String prefix = tableName + ".";
        return expr.startsWith(prefix) ? expr.substring(prefix.length()) : null;
    }

    public static String buildPromptComment(List<ConversationMessage> history) {
        List<String> userMessages = new ArrayList<>();
        for (ConversationMessage msg : history) {
            if ("user".equals(msg.role)) {
                userMessages.add(msg.content);
            }
        }
        if (userMessages.isEmpty()) {
            return "";
        }
        StringBuilder sb = new StringBuilder("/* AI:\n");
        if (userMessages.size() == 1) {
            String[] lines = userMessages.get(0).replaceAll("\\r", "").split("\n", -1);
            for (int i = 0; i < lines.length; i++) {
                sb.append("   ").append(lines[i].replaceAll("^\\s+", ""));
                if (i < lines.length - 1) {
                    sb.append("\n");
                }
            }
        } else {
            for (String msg : userMessages) {
                sb.append("   - ").append(msg.replaceAll("[ \\t]*[\\r\\n]+[ \\t]*", " ").trim()).append("\n");
            }
            sb.setLength(sb.length() - 1);
        }
        sb.append("\n */");
        return sb.toString();
    }

    /** Loads the saved AI provider config from UISettings. */
    public static AIProviderConfig loadConfig() {
        return new AIProviderPanel().getConfig();
    }

    private static String checkboxSettingsKey(AIProviderConfig config, ExecutionContext executionContext) {
        String folder = executionContext != null ? executionContext.getQualifiedDatamodelFolder() : "";
        return config.apiUrl + "|" + config.model + "|" + (folder != null ? folder : "");
    }

    public static boolean loadSmartSelection(AIProviderConfig config, ExecutionContext executionContext) {
        Object stored = UISettings.restore("aiSmartSelection_" + checkboxSettingsKey(config, executionContext));
        return stored instanceof Boolean ? (Boolean) stored : false;
    }

    public static boolean loadOmitColumnTypes(AIProviderConfig config, ExecutionContext executionContext) {
        Object stored = UISettings.restore("aiOmitTypes_" + checkboxSettingsKey(config, executionContext));
        return stored instanceof Boolean ? (Boolean) stored : false;
    }

    public static void saveCheckboxStates(AIProviderConfig config, ExecutionContext executionContext, boolean omitColumnTypes, boolean smartSelection) {
        String key = checkboxSettingsKey(config, executionContext);
        UISettings.store("aiOmitTypes_" + key, omitColumnTypes);
        UISettings.store("aiSmartSelection_" + key, smartSelection);
    }

    public static String loadSystemPromptTemplate() {
        String saved = (String) UISettings.restore(SystemPromptPanel.SETTING_SYSTEM_PROMPT);
        return (saved != null && !saved.isEmpty()) ? saved : null;
    }

    public static String loadFirstPassSystemPromptTemplate() {
        String saved = (String) UISettings.restore(SystemPromptPanel.SETTING_FIRST_PASS_SYSTEM_PROMPT);
        return (saved != null && !saved.isEmpty()) ? saved : null;
    }

    private static final Pattern CODE_FENCE_PATTERN = Pattern.compile(
            "(?s)\\A([`~]{3})[a-zA-Z0-9-]*[ \\t]*\\r?\\n(.+?)\\r?\\n\\1\\z");

    public static String stripMarkdownCodeFence(String text) {
        Matcher m = CODE_FENCE_PATTERN.matcher(text);
        return m.matches() ? m.group(2).trim() : text;
    }

    /**
     * Extracts the AI prompt from the comment header of a generated SQL statement.
     * Returns the last prompt line (stripped of list prefix), or null if none is found.
     */
    public static String extractPrompt(String sql) {
        if (sql == null) return null;
        Matcher m = AI_COMMENT_PATTERN.matcher(sql + "*/"); // add fake closing comment to allow matching unterminated comments
        if (!m.find()) return null;
        return m.group(1);
    }
}

// TODO session management: if the provider supports it, we could keep a session ID and reuse it for subsequent calls to maintain context without resending the full schema each time.

// TODO
// TODO add comments to datamodel context of API call. Offer "omit" checkbox. 
// TODO ? add support for function calls (e.g. OpenAI function calling) to allow the model to return structured data (e.g. list of relevant tables) without needing to parse text responses. This would be more robust than relying on the model to format its output correctly for the smart table selection step.
