/**
 */
package mltop10;

import org.eclipse.emf.ecore.EFactory;

/**
 * <!-- begin-user-doc -->
 * The <b>Factory</b> for the model.
 * It provides a create method for each non-abstract class of the model.
 * <!-- end-user-doc -->
 * @see mltop10.Mltop10Package
 * @generated
 */
public interface Mltop10Factory extends EFactory {
	/**
	 * The singleton instance of the factory.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	Mltop10Factory eINSTANCE = mltop10.impl.Mltop10FactoryImpl.init();

	/**
	 * Returns a new object of class '<em>ML Model</em>'.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @return a new object of class '<em>ML Model</em>'.
	 * @generated
	 */
	MLModel createMLModel();

	/**
	 * Returns a new object of class '<em>AI Algorithm</em>'.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @return a new object of class '<em>AI Algorithm</em>'.
	 * @generated
	 */
	AIAlgorithm createAIAlgorithm();

	/**
	 * Returns a new object of class '<em>Training Data</em>'.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @return a new object of class '<em>Training Data</em>'.
	 * @generated
	 */
	TrainingData createTrainingData();

	/**
	 * Returns a new object of class '<em>AI Application</em>'.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @return a new object of class '<em>AI Application</em>'.
	 * @generated
	 */
	AIApplication createAIApplication();

	/**
	 * Returns a new object of class '<em>Training Data Server</em>'.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @return a new object of class '<em>Training Data Server</em>'.
	 * @generated
	 */
	TrainingDataServer createTrainingDataServer();

	/**
	 * Returns a new object of class '<em>Secure AI Service</em>'.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @return a new object of class '<em>Secure AI Service</em>'.
	 * @generated
	 */
	SecureAIService createSecureAIService();

	/**
	 * Returns a new object of class '<em>Feedback Data</em>'.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @return a new object of class '<em>Feedback Data</em>'.
	 * @generated
	 */
	FeedbackData createFeedbackData();

	/**
	 * Returns a new object of class '<em>Secure Comm Path</em>'.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @return a new object of class '<em>Secure Comm Path</em>'.
	 * @generated
	 */
	SecureCommPath createSecureCommPath();

	/**
	 * Returns a new object of class '<em>Threat Comments</em>'.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @return a new object of class '<em>Threat Comments</em>'.
	 * @generated
	 */
	ThreatComments createThreatComments();

	/**
	 * Returns a new object of class '<em>AI Scenario</em>'.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @return a new object of class '<em>AI Scenario</em>'.
	 * @generated
	 */
	AIScenario createAIScenario();

	/**
	 * Returns a new object of class '<em>AI Service</em>'.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @return a new object of class '<em>AI Service</em>'.
	 * @generated
	 */
	AIService createAIService();

	/**
	 * Returns the package supported by this factory.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @return the package supported by this factory.
	 * @generated
	 */
	Mltop10Package getMltop10Package();

} //Mltop10Factory
