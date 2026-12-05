import { StrictMode } from 'react'
import { createRoot } from 'react-dom/client'
import './App.css'
import App from './App.tsx'
import RuleMachinePage from './rule-machine-editor/RuleMachinePage';

createRoot(document.getElementById('root')!).render(
  <StrictMode>
    <App />
    <RuleMachinePage />
  </StrictMode>,
)
