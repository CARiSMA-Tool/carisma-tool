/**
 */
package mltop10.util;

import mltop10.*;

import org.eclipse.emf.ecore.EObject;
import org.eclipse.emf.ecore.EPackage;

import org.eclipse.emf.ecore.util.Switch;

/**
 * <!-- begin-user-doc -->
 * The <b>Switch</b> for the model's inheritance hierarchy.
 * It supports the call {@link #doSwitch(EObject) doSwitch(object)}
 * to invoke the <code>caseXXX</code> method for each class of the model,
 * starting with the actual class of the object
 * and proceeding up the inheritance hierarchy
 * until a non-null result is returned,
 * which is the result of the switch.
 * <!-- end-user-doc -->
 * @see mltop10.Mltop10Package
 * @generated
 */
public class Mltop10Switch<T> extends Switch<T> {
	/**
	 * The cached model package
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	protected static Mltop10Package modelPackage;

	/**
	 * Creates an instance of the switch.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	public Mltop10Switch() {
		if (modelPackage == null) {
			modelPackage = Mltop10Package.eINSTANCE;
		}
	}

	/**
	 * Checks whether this is a switch for the given package.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @param ePackage the package in question.
	 * @return whether this is a switch for the given package.
	 * @generated
	 */
	@Override
	protected boolean isSwitchFor(EPackage ePackage) {
		return ePackage == modelPackage;
	}

	/**
	 * Calls <code>caseXXX</code> for each class of the model until one returns a non null result; it yields that result.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @return the first non-null result returned by a <code>caseXXX</code> call.
	 * @generated
	 */
	@Override
	protected T doSwitch(int classifierID, EObject theEObject) {
		switch (classifierID) {
			case Mltop10Package.ML_MODEL: {
				MLModel mlModel = (MLModel)theEObject;
				T result = caseMLModel(mlModel);
				if (result == null) result = defaultCase(theEObject);
				return result;
			}
			case Mltop10Package.AI_ALGORITHM: {
				AIAlgorithm aiAlgorithm = (AIAlgorithm)theEObject;
				T result = caseAIAlgorithm(aiAlgorithm);
				if (result == null) result = defaultCase(theEObject);
				return result;
			}
			case Mltop10Package.TRAINING_DATA: {
				TrainingData trainingData = (TrainingData)theEObject;
				T result = caseTrainingData(trainingData);
				if (result == null) result = defaultCase(theEObject);
				return result;
			}
			case Mltop10Package.AI_APPLICATION: {
				AIApplication aiApplication = (AIApplication)theEObject;
				T result = caseAIApplication(aiApplication);
				if (result == null) result = defaultCase(theEObject);
				return result;
			}
			case Mltop10Package.TRAINING_DATA_SERVER: {
				TrainingDataServer trainingDataServer = (TrainingDataServer)theEObject;
				T result = caseTrainingDataServer(trainingDataServer);
				if (result == null) result = defaultCase(theEObject);
				return result;
			}
			case Mltop10Package.SECURE_AI_SERVICE: {
				SecureAIService secureAIService = (SecureAIService)theEObject;
				T result = caseSecureAIService(secureAIService);
				if (result == null) result = defaultCase(theEObject);
				return result;
			}
			case Mltop10Package.FEEDBACK_DATA: {
				FeedbackData feedbackData = (FeedbackData)theEObject;
				T result = caseFeedbackData(feedbackData);
				if (result == null) result = defaultCase(theEObject);
				return result;
			}
			case Mltop10Package.SECURE_COMM_PATH: {
				SecureCommPath secureCommPath = (SecureCommPath)theEObject;
				T result = caseSecureCommPath(secureCommPath);
				if (result == null) result = defaultCase(theEObject);
				return result;
			}
			case Mltop10Package.THREAT_COMMENTS: {
				ThreatComments threatComments = (ThreatComments)theEObject;
				T result = caseThreatComments(threatComments);
				if (result == null) result = defaultCase(theEObject);
				return result;
			}
			case Mltop10Package.AI_SCENARIO: {
				AIScenario aiScenario = (AIScenario)theEObject;
				T result = caseAIScenario(aiScenario);
				if (result == null) result = defaultCase(theEObject);
				return result;
			}
			case Mltop10Package.AI_SERVICE: {
				AIService aiService = (AIService)theEObject;
				T result = caseAIService(aiService);
				if (result == null) result = defaultCase(theEObject);
				return result;
			}
			default: return defaultCase(theEObject);
		}
	}

	/**
	 * Returns the result of interpreting the object as an instance of '<em>ML Model</em>'.
	 * <!-- begin-user-doc -->
	 * This implementation returns null;
	 * returning a non-null result will terminate the switch.
	 * <!-- end-user-doc -->
	 * @param object the target of the switch.
	 * @return the result of interpreting the object as an instance of '<em>ML Model</em>'.
	 * @see #doSwitch(org.eclipse.emf.ecore.EObject) doSwitch(EObject)
	 * @generated
	 */
	public T caseMLModel(MLModel object) {
		return null;
	}

	/**
	 * Returns the result of interpreting the object as an instance of '<em>AI Algorithm</em>'.
	 * <!-- begin-user-doc -->
	 * This implementation returns null;
	 * returning a non-null result will terminate the switch.
	 * <!-- end-user-doc -->
	 * @param object the target of the switch.
	 * @return the result of interpreting the object as an instance of '<em>AI Algorithm</em>'.
	 * @see #doSwitch(org.eclipse.emf.ecore.EObject) doSwitch(EObject)
	 * @generated
	 */
	public T caseAIAlgorithm(AIAlgorithm object) {
		return null;
	}

	/**
	 * Returns the result of interpreting the object as an instance of '<em>Training Data</em>'.
	 * <!-- begin-user-doc -->
	 * This implementation returns null;
	 * returning a non-null result will terminate the switch.
	 * <!-- end-user-doc -->
	 * @param object the target of the switch.
	 * @return the result of interpreting the object as an instance of '<em>Training Data</em>'.
	 * @see #doSwitch(org.eclipse.emf.ecore.EObject) doSwitch(EObject)
	 * @generated
	 */
	public T caseTrainingData(TrainingData object) {
		return null;
	}

	/**
	 * Returns the result of interpreting the object as an instance of '<em>AI Application</em>'.
	 * <!-- begin-user-doc -->
	 * This implementation returns null;
	 * returning a non-null result will terminate the switch.
	 * <!-- end-user-doc -->
	 * @param object the target of the switch.
	 * @return the result of interpreting the object as an instance of '<em>AI Application</em>'.
	 * @see #doSwitch(org.eclipse.emf.ecore.EObject) doSwitch(EObject)
	 * @generated
	 */
	public T caseAIApplication(AIApplication object) {
		return null;
	}

	/**
	 * Returns the result of interpreting the object as an instance of '<em>Training Data Server</em>'.
	 * <!-- begin-user-doc -->
	 * This implementation returns null;
	 * returning a non-null result will terminate the switch.
	 * <!-- end-user-doc -->
	 * @param object the target of the switch.
	 * @return the result of interpreting the object as an instance of '<em>Training Data Server</em>'.
	 * @see #doSwitch(org.eclipse.emf.ecore.EObject) doSwitch(EObject)
	 * @generated
	 */
	public T caseTrainingDataServer(TrainingDataServer object) {
		return null;
	}

	/**
	 * Returns the result of interpreting the object as an instance of '<em>Secure AI Service</em>'.
	 * <!-- begin-user-doc -->
	 * This implementation returns null;
	 * returning a non-null result will terminate the switch.
	 * <!-- end-user-doc -->
	 * @param object the target of the switch.
	 * @return the result of interpreting the object as an instance of '<em>Secure AI Service</em>'.
	 * @see #doSwitch(org.eclipse.emf.ecore.EObject) doSwitch(EObject)
	 * @generated
	 */
	public T caseSecureAIService(SecureAIService object) {
		return null;
	}

	/**
	 * Returns the result of interpreting the object as an instance of '<em>Feedback Data</em>'.
	 * <!-- begin-user-doc -->
	 * This implementation returns null;
	 * returning a non-null result will terminate the switch.
	 * <!-- end-user-doc -->
	 * @param object the target of the switch.
	 * @return the result of interpreting the object as an instance of '<em>Feedback Data</em>'.
	 * @see #doSwitch(org.eclipse.emf.ecore.EObject) doSwitch(EObject)
	 * @generated
	 */
	public T caseFeedbackData(FeedbackData object) {
		return null;
	}

	/**
	 * Returns the result of interpreting the object as an instance of '<em>Secure Comm Path</em>'.
	 * <!-- begin-user-doc -->
	 * This implementation returns null;
	 * returning a non-null result will terminate the switch.
	 * <!-- end-user-doc -->
	 * @param object the target of the switch.
	 * @return the result of interpreting the object as an instance of '<em>Secure Comm Path</em>'.
	 * @see #doSwitch(org.eclipse.emf.ecore.EObject) doSwitch(EObject)
	 * @generated
	 */
	public T caseSecureCommPath(SecureCommPath object) {
		return null;
	}

	/**
	 * Returns the result of interpreting the object as an instance of '<em>Threat Comments</em>'.
	 * <!-- begin-user-doc -->
	 * This implementation returns null;
	 * returning a non-null result will terminate the switch.
	 * <!-- end-user-doc -->
	 * @param object the target of the switch.
	 * @return the result of interpreting the object as an instance of '<em>Threat Comments</em>'.
	 * @see #doSwitch(org.eclipse.emf.ecore.EObject) doSwitch(EObject)
	 * @generated
	 */
	public T caseThreatComments(ThreatComments object) {
		return null;
	}

	/**
	 * Returns the result of interpreting the object as an instance of '<em>AI Scenario</em>'.
	 * <!-- begin-user-doc -->
	 * This implementation returns null;
	 * returning a non-null result will terminate the switch.
	 * <!-- end-user-doc -->
	 * @param object the target of the switch.
	 * @return the result of interpreting the object as an instance of '<em>AI Scenario</em>'.
	 * @see #doSwitch(org.eclipse.emf.ecore.EObject) doSwitch(EObject)
	 * @generated
	 */
	public T caseAIScenario(AIScenario object) {
		return null;
	}

	/**
	 * Returns the result of interpreting the object as an instance of '<em>AI Service</em>'.
	 * <!-- begin-user-doc -->
	 * This implementation returns null;
	 * returning a non-null result will terminate the switch.
	 * <!-- end-user-doc -->
	 * @param object the target of the switch.
	 * @return the result of interpreting the object as an instance of '<em>AI Service</em>'.
	 * @see #doSwitch(org.eclipse.emf.ecore.EObject) doSwitch(EObject)
	 * @generated
	 */
	public T caseAIService(AIService object) {
		return null;
	}

	/**
	 * Returns the result of interpreting the object as an instance of '<em>EObject</em>'.
	 * <!-- begin-user-doc -->
	 * This implementation returns null;
	 * returning a non-null result will terminate the switch, but this is the last case anyway.
	 * <!-- end-user-doc -->
	 * @param object the target of the switch.
	 * @return the result of interpreting the object as an instance of '<em>EObject</em>'.
	 * @see #doSwitch(org.eclipse.emf.ecore.EObject)
	 * @generated
	 */
	@Override
	public T defaultCase(EObject object) {
		return null;
	}

} //Mltop10Switch
