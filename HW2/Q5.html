<!DOCTYPE html>
<html lang="en">
<head>
    <meta charset="UTF-8">
    <title>Game Ratings Choropleth Map</title>
    <script src="https://d3js.org/d3.v5.min.js"></script>
    <script src="lib/d3-tip.min.js"></script>
    <script src="lib/d3-legend.min.js"></script>
    <style>
        .country {
            stroke: #fff;
            stroke-width: 0.5px;
        }

        .legend {
            font-size: 12px;
        }

        .legend rect {
            stroke: #000;
            stroke-width: 0.5px;
        }

        .d3-tip {
            line-height: 1;
            font-size: 12px;
            padding: 5px;
            background: lightsteelblue;
            border: 1px solid gray;
            border-radius: 3px;
            pointer-events: none;
        }
    </style>
</head>
<body>
    <h1>Game Ratings Choropleth Map</h1>
    
    <!-- Dropdown for years -->
    <select id="yearDropdown"></select>

    <!-- Choropleth map -->
    <svg id="choropleth" width="960" height="600"></svg>

    <!-- Legend -->
    <svg id="legend" width="100" height="200"></svg>

    <div id="username" style="margin-top: 20px; text-align: center;">
        <p>Username: omalcolm6</p>
    </div>

    <script>
        const width = 960, height = 600;

        const svg = d3.select("#choropleth")
            .attr("width", width)
            .attr("height", height);

        const countriesGroup = svg.append("g").attr("id", "countries");

        const projection = d3.geoNaturalEarth1().translate([width / 2, height / 2]);
        const path = d3.geoPath().projection(projection);

        // Define the color scale for ratings with manual thresholds
        const thresholds = [0, 25, 50, 75, 100];
        const colorRange = ["#f7fbff", "#6baed6", "#2171b5", "#08306b"];
        const colorScale = d3.scaleQuantize()
            .domain([0, 100]) // Adjust this range based on data
            .range(["#f7fbff", "#c6dbef", "#6baed6", "#08306b"]);

        // Create a tooltip instance using d3-tip
        const tooltip = d3.tip()
    .attr("class", "d3-tip")
    .attr("id", "tooltip")
    .offset([-10, 0])
    .html(function(d) {
        const data = traffickingByCountry[d.properties.name] || {
            incidents: "N/A",
            fine: "N/A",
            imprisonment: "N/A"
        };

        // Format numbers to 2 decimal places if they are not "N/A"
        const fine = data.fine !== "N/A" ? data.fine.toFixed(2) : "N/A";
        const imprisonment = data.imprisonment !== "N/A" ? data.imprisonment.toFixed(2) : "N/A";

        return `
            <strong>Country name:</strong> ${d.properties.name}<br>
            <strong>Year:</strong> ${String(selectedYear)}<br>
            <strong>Number of Incidents:</strong> ${String(data.incidents)}<br>
            <strong>Average Fine:</strong> ${String(fine)}<br>
            <strong>Average Imprisonment:</strong> ${String(imprisonment)}
        `;
    });


        svg.call(tooltip);

        let traffickingByCountry = {};
        let selectedYear = null;

        // Create reference to the #legend SVG element
        const legendSvg = d3.select("#legend");

        // Load the data and initialize the map
        Promise.all([
            d3.json("data/world_countries.json"), // Corrected path for GeoJSON file
            d3.csv("data/wildlife_trafficking.csv") // Corrected path for CSV file
        ]).then(([world, data]) => {
            // Extract unique years from the data and sort them
            const years = [...new Set(data.map(d => d.Year))].sort((a, b) => a - b);

            // Log the years to ensure they're correct
            console.log(years);

            // Check if there are years available
            if (years.length > 0) {
                // Set the default year to the first year in the list
                selectedYear = years[0];

                // Populate the dropdown with the years
                const dropdown = d3.select("#yearDropdown");
                dropdown.selectAll("option")
                    .data(years)
                    .enter()
                    .append("option")
                    .text(d => d)
                    .attr("value", d => d);

                // Trigger the updateMap function with the default year
                updateMap(world, data, selectedYear);

                // Set up the dropdown change event
                dropdown.on("change", () => {
                    selectedYear = dropdown.node().value;
                    updateMap(world, data, selectedYear);
                });
            } else {
                console.error("No years found in the data.");
            }

        }).catch(err => {
            console.error("Error loading data:", err);
        });

        function updateMap(world, data, year) {
            // Remove the old map
            d3.select("#countries").selectAll("path").remove();

            // Filter the data for the selected year
            const yearData = data.filter(d => d.Year == year);

            // Map trafficking data to countries
            traffickingByCountry = Object.fromEntries(yearData.map(d => [
                d["Country of Incident"],
                {
                    incidents: +d["Number_of_Incidents"],
                    fine: +d["Average_Fine"],
                    imprisonment: +d["Average_Imprisonment"]
                }
            ]));

            console.log("Trafficking Data by Country:", traffickingByCountry);

            const incidents = yearData.map(d => +d["Number_of_Incidents"]).filter(d => !isNaN(d));
            colorScale.domain(thresholds.slice(1, thresholds.length - 1));

            const countries = d3.select("#countries").selectAll("path")
                .data(world.features);

            countries.enter()
                .append("path")
                .attr("d", path)
                .attr("class", "country")
                .merge(countries)
                .attr("fill", d => {
                    const data = traffickingByCountry[d.properties.name];
                    return data ? colorScale(data.incidents) : "#ccc";
                })
                .on("mouseover", tooltip.show)
                .on("mouseout", tooltip.hide);

            countries.exit().remove();

            updateLegend();
        }

        function updateLegend() {
    // Clear the previous legend
    legendSvg.selectAll("*").remove();

    // Create a legend instance
    const legend = d3.legendColor()
        .scale(colorScale) // Link the colorScale
        .labelFormat(d3.format(".0f")) // Format the labels (e.g., 0 decimal places)
        .title("Number of Incidents") // Legend title
        .orient("vertical"); // Vertical layout

    // Append the legend to the SVG
    legendSvg.call(legend);
}

    </script>
</body>
</html>
