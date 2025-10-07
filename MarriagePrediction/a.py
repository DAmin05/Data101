import pandas as pd
from sklearn.ensemble import RandomForestClassifier
from sklearn.metrics import accuracy_score

# Load the datasets
train_data = pd.read_csv("couplesTrain.csv")
test_data = pd.read_csv("CouplesTestStudents.csv")

# Ensure 'Outcome' in train data is categorical
train_data['Outcome'] = train_data['Outcome'].astype('category')

# Split features and target in train data
X_train = train_data.drop(columns=['Outcome'])
y_train = train_data['Outcome']

# Apply one-hot encoding for categorical features
X_train_encoded = pd.get_dummies(X_train, columns=['GroomMB', 'BrideMB'], drop_first=True)
X_test_encoded = pd.get_dummies(test_data.drop(columns=['ID']), columns=['GroomMB', 'BrideMB'], drop_first=True)

# Align the test dataset columns with the training dataset
X_test_encoded = X_test_encoded.reindex(columns=X_train_encoded.columns, fill_value=0)

# Train Random Forest model
rf_model = RandomForestClassifier(n_estimators=100, random_state=42)
rf_model.fit(X_train_encoded, y_train)

# Predict outcomes for the test data
test_predictions = rf_model.predict(X_test_encoded)

# Add predictions to the test data
test_data['PredictedOutcome'] = test_predictions

# Save the updated test data with predictions to a file named 'a.csv'
test_data.to_csv("a.csv", index=False)

# Evaluate model on training data
train_predictions = rf_model.predict(X_train_encoded)
train_accuracy = accuracy_score(y_train, train_predictions)

# Print accuracy and file saved
print(f"Accuracy on training data: {train_accuracy * 100:.2f}%")
print("Predictions saved to 'a.csv'")
