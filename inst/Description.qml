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
		title:			qsTr("Descriptive Statistics")
		func:			"Descriptives"
	}
}
