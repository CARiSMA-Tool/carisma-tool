package carisma.check.mltop10checks.modelpoisoning;

import java.util.Map;
import java.util.Set;

import org.eclipse.uml2.uml.Artifact;

import carisma.check.mltop10checks.common.AbstractMLTop10ThreatCheck;
import carisma.core.checks.CarismaCheckWithID;
import carisma.core.checks.CheckParameter;
import carisma.profile.umlsec.mltop10.MLTop10;
import carisma.profile.umlsec.mltop10.MLTop10Util;

/**
 * analyzes an deployment diagram with respect to model poisoning rules.
 * 
 * @author Alexander Peikert
 *
 */

public class ModelPoisoningCheck extends AbstractMLTop10ThreatCheck implements CarismaCheckWithID {

	public static final String CHECK_ID = "carisma.check.mltop10checks.modelpoisoning";
	public static final String CHECK_NAME = "MLTop10 Model Poisoning Attack Check";
	public static final String THREAT_COMMENT_ATTRIBUTE = "ModelPoisoning";
	public static final String THREAT_NAME = "MLTop10 Model Poisoning Attack";

	@Override
	public boolean runCheck(Map<String, CheckParameter> parameters) {

		// ---------------------------------------------------------
		// populate collections
		Set<Artifact> mlmodels = MLTop10Util.getStereotypedElements(modelEl, Artifact.class, MLTop10.MLModel);
		Set<Artifact> aialgorithms = MLTop10Util.getStereotypedElements(modelEl, Artifact.class, MLTop10.AIAlgorithm);

		// ---------------------------------------------------------
		// Check numbers of elements relevant for this check
		this.addInfo("Your model contains " + mlmodels.size() + " ML Model(s) and " + aialgorithms.size()
				+ " AI Algorithms(s).");
		if (mlmodels.isEmpty()) {
			this.addInfo(
					"Your model does not contain any information on the ML Model. Therefore, it cannot be ensured that your scenario contains mitigations against the threat 'Model Poisoning Attack'.");
		}
		if (aialgorithms.isEmpty()) {
			this.addInfo(
					"Your model does not contain any information on the AI Application. Therefore, it cannot be ensured that your scenario contains mitigations against 'Model Poisoning Attack'.");
		}

		// ---------------------------------------------------------
		// Check the specific prevention mechanisms
		// ---------------------------------------------------------

		// ---------------------------------------------------------
		// 1. Regularisation
		for (Artifact el : aialgorithms) {
			if (!MLTop10Util.isTaggedValueTrue(el, MLTop10.AIAlgorithm, "Regularisation")) {
				this.addWarning("1. AI Algorithm '" + el.getName() + "' does not use any regularisation techniques.");
			} else {
				this.addInfo("1. AI Algorithm '" + el.getName() + "' uses regularisation techniques.");
			}
		}

		// ---------------------------------------------------------
		// 2. Robust Model Design
		for (Artifact el : mlmodels) {
			if (!MLTop10Util.isTaggedValueTrue(el, MLTop10.MLModel, "RobustModelDesign")) {
				this.addWarning("2. ML Model '" + el.getName() + "' does not have a robust architecture.");
			} else {
				this.addInfo("2. ML Model '" + el.getName() + "' has a robust architecture.");
			}
		}

		// ---------------------------------------------------------
		// 3. Cryptographic Techniques
		for (Artifact el : mlmodels) {
			if (!MLTop10Util.isTaggedValueTrue(el, MLTop10.MLModel, "CryptographicallySecured")) {
				this.addWarning("3. ML Model '" + el.getName() + "' does not use any cryptographic techniques.");
			} else {
				this.addInfo("3. ML Model '" + el.getName() + "' uses cryptographic techniques.");
			}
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
