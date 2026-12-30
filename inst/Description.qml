import QtQuick
import JASP.Module

Description
{
	title		: qsTr("Descriptives (NeoR)")
	description	: qsTr("Explore the data with tables and plots (R NG SDK)")
	icon		: "analysis-descriptives.svg"
	hasWrappers	: false
	preloadData	: false

	Analysis
	{
		title		: qsTr("Descriptive Statistics")
		func		: "Descriptives"
	}

	Analysis
	{
		title		: qsTr("Raincloud Plots")
		func		: "raincloudPlots"
	}

	Analysis
	{
		title		: qsTr("Time Series Descriptives")
		func		: "DescriptivesTimeSeries"
	}

	Analysis
	{
		title		: qsTr("Flexplot")
		qml			: "Flexplot.qml"
		func		: "flexplot"
		preloadData	: false
	}

	Analysis
	{
		title		: qsTr("Plot Builder")
		qml			: "jaspPlotBuilder.qml"
		func		: "jaspPlotBuilder"
		preloadData	: false
	}
}
