function chart(data) {
  // Set the dimensions of the chart
  const width = 600;
  const isMobile = window.matchMedia("(max-width: 576px)").matches;
  const height = isMobile ? 560 : 600;
  const marginTop = 0;
  const marginRight = 0;
  const marginLeft = 0;
  const marginBottom = 0;

  // Select the chart container
  const chartContainer = d3.select("#chart");

  // Axes
  const x = d3
    .scaleLinear()
    .domain([0.5, 10.5])
    .range([marginLeft, width - marginRight]);

  const y = d3
    .scaleLinear()
    .domain([0.5, 10.5])
    .range([height - marginBottom, marginTop]);

  // Create the SVG container
  const svg = chartContainer
    .append("svg")
    .attr("viewBox", `0 0 ${width} ${height}`)
    .attr("preserveAspectRatio", "xMidYMid meet")
    .style("width", "100%")
    .style("height", "auto")
    .append("g");

  const categoriesForVariable = (variable) =>
    [...new Set(data.filter((d) => d.variable === variable).map((d) => d.category))];
  const transitionDuration = 650;

  const draw = (variable) => {
    const categories = categoriesForVariable(variable);
    const xBand = d3
      .scaleBand()
      .domain(categories)
      .range([marginLeft + 20, width - marginRight - 20])
      .paddingInner(categories.length > 3 ? 0.15 : 0.05)
      .paddingOuter(categories.length > 3 ? 0.15 : 0.03);

    const categoryLabelY = isMobile ? 180 : 100;
    const dotStartY = isMobile ? 225 : 145;
    const dotRowSpacing = isMobile ? 30 : 42;
    const letterColumnSpacing = 20;
    const peopleSize = isMobile ? 36 : 42;
    const dotColumns = (count) =>
      Math.min(count, Math.max(3, Math.floor((xBand.bandwidth() - 12) / letterColumnSpacing)));

    categoryLabelsLayer
      .selectAll("text.category-label")
      .data(categories)
      .join("text")
      .attr("class", "category-label")
      .attr("x", (d) => xBand(d) + xBand.bandwidth() / 2)
      .attr("y", categoryLabelY)
      .attr("text-anchor", "middle")
      .attr("font-size", categories.length > 3 ? "20px" : "24px")
      .text((d) => d);

    const people = data.filter((d) => d.variable === variable);
    const personX = (d) => {
      const band = xBand(d.category);
      const columns = dotColumns(d.n);
      const column = d.i % columns;
      const spacing = Math.min(
        letterColumnSpacing,
        (xBand.bandwidth() - 12) / Math.max(columns - 1, 1)
      );
      return band + xBand.bandwidth() / 2 +
        (column - (columns - 1) / 2) * spacing;
    };
    const personY = (d) => {
      const columns = dotColumns(d.n);
      const row = Math.floor(d.i / columns);
      return dotStartY + row * dotRowSpacing;
    };

    const personJoin = peopleLayer
      .selectAll("text.person-letter")
      .interrupt()
      .data(people, (d) => d.id);

    personJoin
      .exit()
      .transition()
      .duration(transitionDuration)
      .attr("opacity", 0)
      .remove();

    const entering = personJoin
      .enter()
      .append("text")
      .attr("class", "person-letter weepeople")
      .attr("text-anchor", "middle")
      .attr("dominant-baseline", "middle")
      .attr("font-size", `${peopleSize}px`)
      .attr("font-weight", "bold")
      .attr("fill", "#7F055F")
      .attr("x", personX)
      .attr("y", personY)
      .attr("opacity", 0)
      .text((d) => d.letter);

    personJoin
      .attr("opacity", 0.35)
      .text((d) => d.letter)
      .transition()
      .duration(transitionDuration)
      .ease(d3.easeCubicInOut)
      .attr("x", personX)
      .attr("y", personY)
      .attr("opacity", 1);

    entering
      .transition()
      .duration(transitionDuration)
      .attr("opacity", 1);
  };

  svg
    .append("foreignObject")
    .attr("x", marginLeft)
    .attr("y", 0)
    .attr("width", width - marginLeft - marginRight)
    .attr("height", 145)
    .append("xhtml:div")
    .attr("class", "variable-tabs")
    .html(
      '<label><input type="radio" name="variable" value="Gender" checked> Gender</label>' +
      '<label><input type="radio" name="variable" value="Age"> Age</label>' +
    '<label><input type="radio" name="variable" value="President"> U.S. President</label>'
    );

  const categoryLabelsLayer = svg.append("g").attr("class", "category-labels");
  const peopleLayer = svg.append("g").attr("class", "people");

  draw("Gender");

  d3.selectAll('input[name="variable"]').on("change", function () {
    draw(this.value);
  });

}

d3.csv("data/data.csv", (d) => ({
  variable: d.variable,
  category: d.category,
  letter: d.letter,
  id: d.id,
})).then((rows) => {
  const counts = d3.rollup(
    rows,
    (values) => values.length,
    (d) => d.variable,
    (d) => d.category
  );
  const indices = new Map();
  const data = rows.map((row) => {
    const key = JSON.stringify([row.variable, row.category]);
    const i = indices.get(key) || 0;
    indices.set(key, i + 1);
    return {
      ...row,
      n: counts.get(row.variable).get(row.category),
      i,
    };
  });

  chart(data);
});
