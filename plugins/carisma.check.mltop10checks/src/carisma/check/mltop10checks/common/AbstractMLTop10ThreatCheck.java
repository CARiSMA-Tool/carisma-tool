package carisma.check.mltop10checks.common;

import java.util.Map;

import carisma.core.analysis.AnalysisHost;
import carisma.core.checks.CheckParameter;
import carisma.profile.umlsec.mltop10.MLTop10;
import carisma.profile.umlsec.mltop10.MLTop10Util;

/**
 * Abstract super class for the ML Security Top 10 checks.
 * 
 * @author Julian Flake
 * @author Alexaner Peikert
 */
public abstract class AbstractMLTop10ThreatCheck extends AbstractMLTop10Check {


	@Override
	public final boolean perform(final Map<String, CheckParameter> parameters, final AnalysisHost newHost) {
		this.modelEl = loadModel(newHost);
		if(this.modelEl == null) {
			return false;
		}
		runCheck(parameters); 
		String comment = MLTop10Util.getTaggedValueString(modelEl, MLTop10.ThreatComments,
				this.getThreatCommentAttribute());
		if (!warningDetected) {
			this.addInfo("=> No vulnerabilities for " + getThreatName() + " detected.");
			if (comment != null && !comment.isEmpty()) {
				this.addInfo("The check did pass and there is an additional comment on the check:");
				this.addInfo(comment);
			}			
			return true;
		} else{
			if (comment != null && !comment.isEmpty()) {
				this.addWarning("The check did not pass, however there is a comment on the check:");
				this.addWarning(comment);
				return true;
			} else {
				this.addError("=> An " + getThreatName() + " is potentially possible and there is no additional comment on that threat!");
				return false;
			}
		} 		
	}

	public abstract String getThreatCommentAttribute();
	
	public abstract String getThreatName();

}
