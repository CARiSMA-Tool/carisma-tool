package carisma.check.mltop10checks.membershipinference;

import java.util.Arrays;
import java.util.Map;
import java.util.Set;

import org.eclipse.uml2.uml.Artifact;
import org.eclipse.uml2.uml.CommunicationPath;
import org.eclipse.uml2.uml.Dependency;
import org.eclipse.uml2.uml.Deployment;
import org.eclipse.uml2.uml.Node;

import carisma.check.mltop10checks.common.AbstractMLTop10ThreatCheck;
import carisma.core.checks.CarismaCheckWithID;
import carisma.core.checks.CheckParameter;
import carisma.profile.umlsec.mltop10.MLTop10;
import carisma.profile.umlsec.mltop10.MLTop10Util;

/**
 * analyzes a deployment diagram with respect to membership inference rules.
 * 
 * @author Alexander Peikert
 * @author Julian Flake
 *
 */

public class MembershipInferenceCheck extends AbstractMLTop10ThreatCheck implements CarismaCheckWithID {

	public static final String CHECK_ID = "carisma.check.mltop10checks.membershipinference";
	public static final String CHECK_NAME = "MLTop10 Membership Inference Attack Check";
	public static final String THREAT_COMMENT_ATTRIBUTE = "MembershipInference";
	public static final String THREAT_NAME = "MLTop10 Membership Inference Attack";

	@Override
	public boolean runCheck(Map<String, CheckParameter> parameters) {

		// ---------------------------------------------------------
		// populate collections
		Set<Artifact> mlmodels = MLTop10Util.getStereotypedElements(modelEl, Artifact.class, MLTop10.MLModel);
		Set<Artifact> aialgorithms = MLTop10Util.getStereotypedElements(modelEl, Artifact.class, MLTop10.AIAlgorithm);
		Set<Artifact> trainingdatas = MLTop10Util.getStereotypedElements(modelEl, Artifact.class, MLTop10.TrainingData);
		Set<CommunicationPath> commPaths = MLTop10Util.getAllElementsOfType(modelEl, CommunicationPath.class);
		Set<Dependency> dependencies = MLTop10Util.getAllElementsOfType(modelEl, Dependency.class);
		Set<Deployment> deployments = MLTop10Util.getAllElementsOfType(modelEl, Deployment.class);

		// ---------------------------------------------------------
		// Check numbers of elements relevant for this check
		this.addInfo("Your model contains " + aialgorithms.size() + " AI Algorithm(s), " + mlmodels.size()
				+ " ML Model(s) and " + trainingdatas.size() + " Training Data(s).");
		if (mlmodels.isEmpty()) {
			this.addInfo("Your model does not contain any information about the ML Model."
					+ " Therefore, it cannot be checked whether the system implements mitigations against 'Membership Inference Attacks'.");
		}
		if (aialgorithms.isEmpty()) {
			this.addInfo("Your model does not contain any information about the AI Algorithms."
					+ " Therefore, it cannot be checked whether the system implements mitigations against 'Membership Inference Attacks'.");
		}
		if (trainingdatas.isEmpty()) {
			this.addInfo("Your model does not contain any information about the Training Data."
					+ " Therefore, it cannot be checked whether the system implements mitigations against 'Membership Inference Attacks'.");
		}

		// ---------------------------------------------------------
		// Check the specific prevention mechanisms
		// ---------------------------------------------------------

		// ---------------------------------------------------------
		// Pre Checks. Public training data and secret communication channels
		for (Artifact el : trainingdatas) {
			if (MLTop10Util.isTaggedValueTrue(el, MLTop10.TrainingData, "Public")) {
				this.addInfo("Pre a. Your Training Data '" + el.getName()
						+ "' is public. Membership Inference does not need to be checked.");
				return true;
			}
		}

		for (Dependency dep : dependencies) {
			if (!(dep.getClients().get(0) instanceof Artifact) || !(dep.getSuppliers().get(0) instanceof Artifact)) {
				continue;
			}
			Artifact from = (Artifact) dep.getClients().get(0);
			Artifact to = (Artifact) dep.getSuppliers().get(0);
			// dependency from ai app to ml model or vice versa
			if (trainingdatas.contains(from) || (trainingdatas.contains(to))) {
				// get relevant nodes
				Node fromNode = MLTop10Util.getDeploymentNode(from, deployments);
				Node toNode = MLTop10Util.getDeploymentNode(to, deployments);
				// check paths between nodes
				for (CommunicationPath path : commPaths) {
					if (MLTop10Util.getMemberNodes(path).containsAll(Arrays.asList(fromNode, toNode))) {
						// secrecy on relevant paths?
						if (!MLTop10Util.isTaggedValueTrue(path, MLTop10.SecureCommPath, "ConfidelityPreserving")) {
							this.addWarning("Pre b. There is a dependency between '" + from.getName() + "' and '"
									+ to.getName()
									+ "', but the communication path between the nodes these artifacts are deployed to, does not fulfill 'secrecy'.");
						}
					}
				}
			}
		}

		// ---------------------------------------------------------
		// 1. Model training on randomized or shuffled data
		for (Artifact el : aialgorithms) {
			if (!MLTop10Util.isTaggedValueTrue(el, MLTop10.AIAlgorithm, "Randomize")) {
				this.addWarning("1. AI Algorithm '" + el.getName() + "' does not randomize during training.");
			} else {
				this.addInfo("1. AI Algorithm '" + el.getName() + "' randomizes during training.");
			}
		}

		// ---------------------------------------------------------
		// 2. Model Obfuscation
		for (Artifact el : mlmodels) {
			if (!MLTop10Util.isTaggedValueTrue(el, MLTop10.MLModel, "Obfuscation")) {
				this.addWarning("2. ML Model '" + el.getName() + "' does not obfuscate its predictions.");
			} else {
				this.addInfo("2. ML Model '" + el.getName() + "' obfuscates its predictions.");
			}
		}

		// ---------------------------------------------------------
		// 3. Regularisation
		for (Artifact el : aialgorithms) {
			if (!MLTop10Util.isTaggedValueTrue(el, MLTop10.AIAlgorithm, "Regularisation")) {
				this.addWarning("3. AI Algorithm '" + el.getName() + "' does not use regularizaiton techniques.");
			} else {
				this.addInfo("3. AI Algorithm '" + el.getName() + "' uses regularization techniques.");
			}
		}

		// ---------------------------------------------------------
		// 4. Reducing the training data
		for (Artifact el : trainingdatas) {
			if (!MLTop10Util.isTaggedValueTrue(el, MLTop10.TrainingData, "Reduced")) {
				this.addWarning("4. Training Data '" + el.getName() + "' is not reduced.");
			} else {
				this.addInfo("4. Training Data '" + el.getName() + "' is reduced.");
			}
		}

		// ---------------------------------------------------------
		// 5. Testing and monitoring
		for (Artifact el : mlmodels) {
			if (!MLTop10Util.isTaggedValueTrue(el, MLTop10.MLModel, "RegularTestingAndMonitoring")) {
				this.addWarning("5. ML Model '" + el.getName() + "' is not regularly tested and monitored.");
			} else {
				this.addInfo("5. ML Model '" + el.getName() + "' is regularly tested and monitored.");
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