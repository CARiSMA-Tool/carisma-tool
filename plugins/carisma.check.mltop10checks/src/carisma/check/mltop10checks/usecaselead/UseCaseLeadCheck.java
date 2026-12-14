package carisma.check.mltop10checks.usecaselead;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.eclipse.uml2.uml.Model;
import org.eclipse.uml2.uml.Package;
import org.json.JSONObject;

import carisma.check.mltop10checks.common.AbstractMLTop10Check;
import carisma.core.checks.CarismaCheckWithID;
import carisma.profile.umlsec.mltop10.MLTop10;
import carisma.profile.umlsec.mltop10.MLTop10Util;

/**
 * analyzes an deployment diagram with respect to transfer learning rules.
 *
 * @author Alexander Peikert
 * @author Julian Flake
 *
 */

public class UseCaseLeadCheck extends AbstractMLTop10Check implements CarismaCheckWithID {

	public static final String CHECK_ID = "carisma.check.mltop10checks.usecaselead";
	public static final String CHECK_NAME = "MLTop10 Use Case Lead Check";
	public static final String THREAT_COMMENT_ATTRIBUTE = "UseCaseLead";
	public static final String THREAT_NAME = "MLTop10 Use Case Lead";

	@Override
	public boolean runCheck() {

		// ---------------------------------------------------------
		Set<Package> aiservice = MLTop10Util.getStereotypedElements(modelEl, Package.class, MLTop10.AIService);
		Set<Model> aiscenarios = MLTop10Util.getStereotypedElements(modelEl, Model.class, MLTop10.AIScenario);

		// Check numbers of elements relevant for this check
		this.addInfo("Your model contains " + aiscenarios.size() + " AI Scenario and " + aiservice.size()
				+ " AI Service(s).");
		if (aiservice.isEmpty()) {
			this.addError(
					"Your model does not contain any information on AI Services. Therefore, a report cannot be created.");
			return false;
		}
		if (aiscenarios.isEmpty()) {
			this.addError(
					"Your model does not contain any information on the AI Scenario. Therefore, a report cannot be created.");
			return false;
		}
		if (aiscenarios.size() > 1) {
			this.addError(
					"Your model contains more than one AI Scenario. Create a separate model for each AI Scenario.");
			return false;
		}

		List<Map<String, String>> aiServices = new ArrayList<>();
		// ---------------------------------------------------------
		// 1. Check if information is missing on the AI Services
		for (Package el : aiservice) {
			String serviceid = MLTop10Util.getTaggedValueString(el, MLTop10.AIService, "ServiceID");
			String servicename = MLTop10Util.getTaggedValueString(el, MLTop10.AIService, "ServiceName");
			String providername = MLTop10Util.getTaggedValueString(el, MLTop10.AIService, "ProviderName");
			String analysisresultpath = MLTop10Util.getTaggedValueString(el, MLTop10.AIService, "AnalysisResultPath");
			String diagrampath = MLTop10Util.getTaggedValueString(el, MLTop10.AIService, "DiagramPath");
			String type = MLTop10Util.getTaggedValueString(el, MLTop10.AIService, "Type");
			String description = MLTop10Util.getTaggedValueString(el, MLTop10.AIService, "Description");

			Map<String, String> service = new LinkedHashMap<>();

			service.put("serviceId", serviceid);
			service.put("providerName", providername);
			service.put("serviceName", servicename);
			service.put("analysisResult", analysisresultpath);
			service.put("diagramFigure", diagrampath);
			service.put("type", type);
			service.put("description", description);

			aiServices.add(service);

		}

		// ---------------------------------------------------------
		// 2. Check if information is missing on the AI Scenario

		Map<String, Object> aiScenario = new LinkedHashMap<>();

		for (Model el : aiscenarios) {
			String name = MLTop10Util.getTaggedValueString(el, MLTop10.AIScenario, "Name");
			String url = MLTop10Util.getTaggedValueString(el, MLTop10.AIScenario, "URL");

			aiScenario.put("name", name);
			aiScenario.put("url", url);
		}

		aiScenario.put("aiservices", aiServices);
		JSONObject report = new JSONObject(aiScenario);

		try {
			byte[] bytes = report.toString().getBytes(StandardCharsets.UTF_8);

			Path modelPath = Path.of(modelEl.eResource().getURI().toString());

			Path outputPath = modelPath.resolveSibling("UseCaseLeadReport.json");

			Files.write(outputPath, bytes);
			this.addInfo("JSON report created: " + outputPath + " Please refresh your project!");

		} catch (Exception e) {
			this.addError("Could not create JSON report: " + e);
			return false;
		}

		// ---------------------------------------------------------
		// Overall result

		return true;
	}

	@Override
	public String getCheckID() {
		return CHECK_ID;
	}

	@Override
	public String getName() {
		return CHECK_NAME;
	}

	@Override
	public String getThreatCommentAttribute() {
		return THREAT_COMMENT_ATTRIBUTE;
	}

	@Override
	public String getThreatName() {
		return THREAT_NAME;
	}

}
