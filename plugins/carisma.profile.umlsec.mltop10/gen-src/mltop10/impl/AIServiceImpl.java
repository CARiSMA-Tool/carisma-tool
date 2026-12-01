/**
 */
package mltop10.impl;

import mltop10.AIService;
import mltop10.Mltop10Package;

import org.eclipse.emf.common.notify.Notification;

import org.eclipse.emf.ecore.EClass;
import org.eclipse.emf.ecore.InternalEObject;

import org.eclipse.emf.ecore.impl.ENotificationImpl;
import org.eclipse.emf.ecore.impl.MinimalEObjectImpl;

/**
 * <!-- begin-user-doc -->
 * An implementation of the model object '<em><b>AI Service</b></em>'.
 * <!-- end-user-doc -->
 * <p>
 * The following features are implemented:
 * </p>
 * <ul>
 *   <li>{@link mltop10.impl.AIServiceImpl#getServiceID <em>Service ID</em>}</li>
 *   <li>{@link mltop10.impl.AIServiceImpl#getServiceName <em>Service Name</em>}</li>
 *   <li>{@link mltop10.impl.AIServiceImpl#getProviderName <em>Provider Name</em>}</li>
 *   <li>{@link mltop10.impl.AIServiceImpl#getAnalysisResultPath <em>Analysis Result Path</em>}</li>
 *   <li>{@link mltop10.impl.AIServiceImpl#getDiagramPath <em>Diagram Path</em>}</li>
 *   <li>{@link mltop10.impl.AIServiceImpl#getType <em>Type</em>}</li>
 *   <li>{@link mltop10.impl.AIServiceImpl#getDescription <em>Description</em>}</li>
 *   <li>{@link mltop10.impl.AIServiceImpl#getBase_Package <em>Base Package</em>}</li>
 * </ul>
 *
 * @generated
 */
public class AIServiceImpl extends MinimalEObjectImpl.Container implements AIService {
	/**
	 * The default value of the '{@link #getServiceID() <em>Service ID</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getServiceID()
	 * @generated
	 * @ordered
	 */
	protected static final String SERVICE_ID_EDEFAULT = null;

	/**
	 * The cached value of the '{@link #getServiceID() <em>Service ID</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getServiceID()
	 * @generated
	 * @ordered
	 */
	protected String serviceID = SERVICE_ID_EDEFAULT;

	/**
	 * The default value of the '{@link #getServiceName() <em>Service Name</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getServiceName()
	 * @generated
	 * @ordered
	 */
	protected static final String SERVICE_NAME_EDEFAULT = null;

	/**
	 * The cached value of the '{@link #getServiceName() <em>Service Name</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getServiceName()
	 * @generated
	 * @ordered
	 */
	protected String serviceName = SERVICE_NAME_EDEFAULT;

	/**
	 * The default value of the '{@link #getProviderName() <em>Provider Name</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getProviderName()
	 * @generated
	 * @ordered
	 */
	protected static final String PROVIDER_NAME_EDEFAULT = null;

	/**
	 * The cached value of the '{@link #getProviderName() <em>Provider Name</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getProviderName()
	 * @generated
	 * @ordered
	 */
	protected String providerName = PROVIDER_NAME_EDEFAULT;

	/**
	 * The default value of the '{@link #getAnalysisResultPath() <em>Analysis Result Path</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getAnalysisResultPath()
	 * @generated
	 * @ordered
	 */
	protected static final String ANALYSIS_RESULT_PATH_EDEFAULT = null;

	/**
	 * The cached value of the '{@link #getAnalysisResultPath() <em>Analysis Result Path</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getAnalysisResultPath()
	 * @generated
	 * @ordered
	 */
	protected String analysisResultPath = ANALYSIS_RESULT_PATH_EDEFAULT;

	/**
	 * The default value of the '{@link #getDiagramPath() <em>Diagram Path</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getDiagramPath()
	 * @generated
	 * @ordered
	 */
	protected static final String DIAGRAM_PATH_EDEFAULT = null;

	/**
	 * The cached value of the '{@link #getDiagramPath() <em>Diagram Path</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getDiagramPath()
	 * @generated
	 * @ordered
	 */
	protected String diagramPath = DIAGRAM_PATH_EDEFAULT;

	/**
	 * The default value of the '{@link #getType() <em>Type</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getType()
	 * @generated
	 * @ordered
	 */
	protected static final String TYPE_EDEFAULT = null;

	/**
	 * The cached value of the '{@link #getType() <em>Type</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getType()
	 * @generated
	 * @ordered
	 */
	protected String type = TYPE_EDEFAULT;

	/**
	 * The default value of the '{@link #getDescription() <em>Description</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getDescription()
	 * @generated
	 * @ordered
	 */
	protected static final String DESCRIPTION_EDEFAULT = null;

	/**
	 * The cached value of the '{@link #getDescription() <em>Description</em>}' attribute.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getDescription()
	 * @generated
	 * @ordered
	 */
	protected String description = DESCRIPTION_EDEFAULT;

	/**
	 * The cached value of the '{@link #getBase_Package() <em>Base Package</em>}' reference.
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @see #getBase_Package()
	 * @generated
	 * @ordered
	 */
	protected org.eclipse.uml2.uml.Package base_Package;

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	protected AIServiceImpl() {
		super();
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	protected EClass eStaticClass() {
		return Mltop10Package.Literals.AI_SERVICE;
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public String getServiceID() {
		return serviceID;
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public void setServiceID(String newServiceID) {
		String oldServiceID = serviceID;
		serviceID = newServiceID;
		if (eNotificationRequired())
			eNotify(new ENotificationImpl(this, Notification.SET, Mltop10Package.AI_SERVICE__SERVICE_ID, oldServiceID, serviceID));
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public String getServiceName() {
		return serviceName;
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public void setServiceName(String newServiceName) {
		String oldServiceName = serviceName;
		serviceName = newServiceName;
		if (eNotificationRequired())
			eNotify(new ENotificationImpl(this, Notification.SET, Mltop10Package.AI_SERVICE__SERVICE_NAME, oldServiceName, serviceName));
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public String getProviderName() {
		return providerName;
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public void setProviderName(String newProviderName) {
		String oldProviderName = providerName;
		providerName = newProviderName;
		if (eNotificationRequired())
			eNotify(new ENotificationImpl(this, Notification.SET, Mltop10Package.AI_SERVICE__PROVIDER_NAME, oldProviderName, providerName));
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public String getAnalysisResultPath() {
		return analysisResultPath;
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public void setAnalysisResultPath(String newAnalysisResultPath) {
		String oldAnalysisResultPath = analysisResultPath;
		analysisResultPath = newAnalysisResultPath;
		if (eNotificationRequired())
			eNotify(new ENotificationImpl(this, Notification.SET, Mltop10Package.AI_SERVICE__ANALYSIS_RESULT_PATH, oldAnalysisResultPath, analysisResultPath));
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public String getDiagramPath() {
		return diagramPath;
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public void setDiagramPath(String newDiagramPath) {
		String oldDiagramPath = diagramPath;
		diagramPath = newDiagramPath;
		if (eNotificationRequired())
			eNotify(new ENotificationImpl(this, Notification.SET, Mltop10Package.AI_SERVICE__DIAGRAM_PATH, oldDiagramPath, diagramPath));
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public String getType() {
		return type;
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public void setType(String newType) {
		String oldType = type;
		type = newType;
		if (eNotificationRequired())
			eNotify(new ENotificationImpl(this, Notification.SET, Mltop10Package.AI_SERVICE__TYPE, oldType, type));
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public String getDescription() {
		return description;
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public void setDescription(String newDescription) {
		String oldDescription = description;
		description = newDescription;
		if (eNotificationRequired())
			eNotify(new ENotificationImpl(this, Notification.SET, Mltop10Package.AI_SERVICE__DESCRIPTION, oldDescription, description));
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public org.eclipse.uml2.uml.Package getBase_Package() {
		if (base_Package != null && base_Package.eIsProxy()) {
			InternalEObject oldBase_Package = (InternalEObject)base_Package;
			base_Package = (org.eclipse.uml2.uml.Package)eResolveProxy(oldBase_Package);
			if (base_Package != oldBase_Package) {
				if (eNotificationRequired())
					eNotify(new ENotificationImpl(this, Notification.RESOLVE, Mltop10Package.AI_SERVICE__BASE_PACKAGE, oldBase_Package, base_Package));
			}
		}
		return base_Package;
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	public org.eclipse.uml2.uml.Package basicGetBase_Package() {
		return base_Package;
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public void setBase_Package(org.eclipse.uml2.uml.Package newBase_Package) {
		org.eclipse.uml2.uml.Package oldBase_Package = base_Package;
		base_Package = newBase_Package;
		if (eNotificationRequired())
			eNotify(new ENotificationImpl(this, Notification.SET, Mltop10Package.AI_SERVICE__BASE_PACKAGE, oldBase_Package, base_Package));
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public Object eGet(int featureID, boolean resolve, boolean coreType) {
		switch (featureID) {
			case Mltop10Package.AI_SERVICE__SERVICE_ID:
				return getServiceID();
			case Mltop10Package.AI_SERVICE__SERVICE_NAME:
				return getServiceName();
			case Mltop10Package.AI_SERVICE__PROVIDER_NAME:
				return getProviderName();
			case Mltop10Package.AI_SERVICE__ANALYSIS_RESULT_PATH:
				return getAnalysisResultPath();
			case Mltop10Package.AI_SERVICE__DIAGRAM_PATH:
				return getDiagramPath();
			case Mltop10Package.AI_SERVICE__TYPE:
				return getType();
			case Mltop10Package.AI_SERVICE__DESCRIPTION:
				return getDescription();
			case Mltop10Package.AI_SERVICE__BASE_PACKAGE:
				if (resolve) return getBase_Package();
				return basicGetBase_Package();
		}
		return super.eGet(featureID, resolve, coreType);
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public void eSet(int featureID, Object newValue) {
		switch (featureID) {
			case Mltop10Package.AI_SERVICE__SERVICE_ID:
				setServiceID((String)newValue);
				return;
			case Mltop10Package.AI_SERVICE__SERVICE_NAME:
				setServiceName((String)newValue);
				return;
			case Mltop10Package.AI_SERVICE__PROVIDER_NAME:
				setProviderName((String)newValue);
				return;
			case Mltop10Package.AI_SERVICE__ANALYSIS_RESULT_PATH:
				setAnalysisResultPath((String)newValue);
				return;
			case Mltop10Package.AI_SERVICE__DIAGRAM_PATH:
				setDiagramPath((String)newValue);
				return;
			case Mltop10Package.AI_SERVICE__TYPE:
				setType((String)newValue);
				return;
			case Mltop10Package.AI_SERVICE__DESCRIPTION:
				setDescription((String)newValue);
				return;
			case Mltop10Package.AI_SERVICE__BASE_PACKAGE:
				setBase_Package((org.eclipse.uml2.uml.Package)newValue);
				return;
		}
		super.eSet(featureID, newValue);
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public void eUnset(int featureID) {
		switch (featureID) {
			case Mltop10Package.AI_SERVICE__SERVICE_ID:
				setServiceID(SERVICE_ID_EDEFAULT);
				return;
			case Mltop10Package.AI_SERVICE__SERVICE_NAME:
				setServiceName(SERVICE_NAME_EDEFAULT);
				return;
			case Mltop10Package.AI_SERVICE__PROVIDER_NAME:
				setProviderName(PROVIDER_NAME_EDEFAULT);
				return;
			case Mltop10Package.AI_SERVICE__ANALYSIS_RESULT_PATH:
				setAnalysisResultPath(ANALYSIS_RESULT_PATH_EDEFAULT);
				return;
			case Mltop10Package.AI_SERVICE__DIAGRAM_PATH:
				setDiagramPath(DIAGRAM_PATH_EDEFAULT);
				return;
			case Mltop10Package.AI_SERVICE__TYPE:
				setType(TYPE_EDEFAULT);
				return;
			case Mltop10Package.AI_SERVICE__DESCRIPTION:
				setDescription(DESCRIPTION_EDEFAULT);
				return;
			case Mltop10Package.AI_SERVICE__BASE_PACKAGE:
				setBase_Package((org.eclipse.uml2.uml.Package)null);
				return;
		}
		super.eUnset(featureID);
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public boolean eIsSet(int featureID) {
		switch (featureID) {
			case Mltop10Package.AI_SERVICE__SERVICE_ID:
				return SERVICE_ID_EDEFAULT == null ? serviceID != null : !SERVICE_ID_EDEFAULT.equals(serviceID);
			case Mltop10Package.AI_SERVICE__SERVICE_NAME:
				return SERVICE_NAME_EDEFAULT == null ? serviceName != null : !SERVICE_NAME_EDEFAULT.equals(serviceName);
			case Mltop10Package.AI_SERVICE__PROVIDER_NAME:
				return PROVIDER_NAME_EDEFAULT == null ? providerName != null : !PROVIDER_NAME_EDEFAULT.equals(providerName);
			case Mltop10Package.AI_SERVICE__ANALYSIS_RESULT_PATH:
				return ANALYSIS_RESULT_PATH_EDEFAULT == null ? analysisResultPath != null : !ANALYSIS_RESULT_PATH_EDEFAULT.equals(analysisResultPath);
			case Mltop10Package.AI_SERVICE__DIAGRAM_PATH:
				return DIAGRAM_PATH_EDEFAULT == null ? diagramPath != null : !DIAGRAM_PATH_EDEFAULT.equals(diagramPath);
			case Mltop10Package.AI_SERVICE__TYPE:
				return TYPE_EDEFAULT == null ? type != null : !TYPE_EDEFAULT.equals(type);
			case Mltop10Package.AI_SERVICE__DESCRIPTION:
				return DESCRIPTION_EDEFAULT == null ? description != null : !DESCRIPTION_EDEFAULT.equals(description);
			case Mltop10Package.AI_SERVICE__BASE_PACKAGE:
				return base_Package != null;
		}
		return super.eIsSet(featureID);
	}

	/**
	 * <!-- begin-user-doc -->
	 * <!-- end-user-doc -->
	 * @generated
	 */
	@Override
	public String toString() {
		if (eIsProxy()) return super.toString();

		StringBuilder result = new StringBuilder(super.toString());
		result.append(" (ServiceID: ");
		result.append(serviceID);
		result.append(", ServiceName: ");
		result.append(serviceName);
		result.append(", ProviderName: ");
		result.append(providerName);
		result.append(", AnalysisResultPath: ");
		result.append(analysisResultPath);
		result.append(", DiagramPath: ");
		result.append(diagramPath);
		result.append(", Type: ");
		result.append(type);
		result.append(", Description: ");
		result.append(description);
		result.append(')');
		return result.toString();
	}

} //AIServiceImpl
