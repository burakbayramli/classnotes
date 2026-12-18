# Euler Gaz Denklem Çözümü MacCormack

Hız $V=(u,v,w)$

$$
\frac{\partial\rho}{\partial t} + \nabla\cdot(\rho\mathbf V) =0.
$$

$$
\frac{\partial(\rho\mathbf V)}{\partial t} +
\nabla\cdot(\rho\mathbf V\mathbf V^T) + \nabla p =0
$$

$$
\dfrac{\partial(\rho E)}{\partial t} +
\nabla \cdot \left[(\rho E+p)\mathbf V \right] = 0
$$

Ya da [1]'deki formu temel alırsak

$$
\frac{\partial\rho}{\partial t}+\nabla\cdot(\rho\mathbf V)=0
$$

$$
\frac{\partial(\rho u)}{\partial t}+\nabla\cdot(\rho u\mathbf V) =
-\frac{\partial p}{\partial x}
$$

$$
\frac{\partial(\rho v)}{\partial t}+\nabla\cdot(\rho v\mathbf V) =
-\frac{\partial p}{\partial y}
$$

$$
\frac{\partial(\rho w)}{\partial t}+\nabla\cdot(\rho w\mathbf V) =
-\frac{\partial p}{\partial z}
$$

$$
\frac{\partial}{\partial t}\left[\rho\left(e+\frac{V^2}{2}\right)\right] +
\nabla\cdot\left[\rho\left(e+\frac{V^2}{2}\right)\mathbf V\right] =
-\frac{\partial(up)}{\partial x} 
- \frac{\partial(vp)}{\partial y} 
- \frac{\partial(wp)}{\partial z}
$$

Kaynaklar

[1] Anderson, *Computational Fluid Dynamics, The Basics With Applications*

[2] Barba, *Practical Numerical Methods with Python*

[3] Bayramli, *Fizik - Sıvı ve Gaz Mekaniği - 1*

